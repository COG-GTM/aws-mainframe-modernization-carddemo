package com.carddemo.account;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.account.domain.Account;
import com.carddemo.account.domain.AccountRepository;
import com.carddemo.common.testsupport.CarddemoPostgres;
import com.carddemo.common.testsupport.ServiceTokenFixture;
import java.math.BigDecimal;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.boot.test.web.server.LocalServerPort;
import org.springframework.http.MediaType;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;
import org.springframework.web.client.RestClient;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.json.JsonMapper;

/** CBTRN02C 2800-UPDATE-ACCOUNT-REC through {@code POST /internal/v1/postings}, once per TRAN-ID. */
@SpringBootTest(webEnvironment = SpringBootTest.WebEnvironment.RANDOM_PORT)
class AccountPostingIT {

    @DynamicPropertySource
    static void database(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "account");
    }

    private static final String BATCH_TOKEN = ServiceTokenFixture.valid("account-service", "BATCH");

    @LocalServerPort
    int port;

    @Autowired
    JdbcTemplate jdbc;

    @Autowired
    AccountRepository accounts;

    record Reply(int status, JsonNode body) {
    }

    @BeforeEach
    void clear() {
        jdbc.execute("TRUNCATE account_postings, accounts");
        Account a = new Account(1L);
        a.setCurrBal(new BigDecimal("194.00"));
        a.setCreditLimit(new BigDecimal("2020.00"));
        a.setCashCreditLimit(new BigDecimal("1020.00"));
        a.setCurrCycCredit(new BigDecimal("50.00"));
        a.setCurrCycDebit(new BigDecimal("-12.34"));
        a.setActiveStatus("Y");
        accounts.save(a);
    }

    @Test
    void aCreditAddsToTheBalanceAndTheCycleCredit() {
        Reply r = post("0000000000000001", 1L, "10.50");

        assertThat(r.status()).isEqualTo(201);
        assertThat(r.body().path("acctId").asString()).isEqualTo("00000000001");
        assertThat(r.body().path("currBal").decimalValue()).isEqualByComparingTo("204.50");
        Account a = accounts.findById(1L).orElseThrow();
        assertThat(a.getCurrBal()).isEqualByComparingTo("204.50");
        assertThat(a.getCurrCycCredit()).isEqualByComparingTo("60.50");
        assertThat(a.getCurrCycDebit()).isEqualByComparingTo("-12.34");
    }

    @Test
    void aDebitAddsToTheBalanceAndTheCycleDebit() {
        assertThat(post("0000000000000002", 1L, "-4.00").status()).isEqualTo(201);

        Account a = accounts.findById(1L).orElseThrow();
        assertThat(a.getCurrBal()).isEqualByComparingTo("190.00");
        assertThat(a.getCurrCycCredit()).isEqualByComparingTo("50.00");
        assertThat(a.getCurrCycDebit()).isEqualByComparingTo("-16.34");
    }

    @Test
    void aReplayReturnsTheStoredResultWithoutPostingTwice() {
        post("0000000000000001", 1L, "10.50");
        Reply replay = post("0000000000000001", 1L, "10.50");

        assertThat(replay.status()).isEqualTo(200);
        assertThat(replay.body().path("applied").asBoolean()).isFalse();
        assertThat(replay.body().path("currBal").decimalValue()).isEqualByComparingTo("204.50");
        assertThat(accounts.findById(1L).orElseThrow().getCurrBal()).isEqualByComparingTo("204.50");
        assertThat(jdbc.queryForObject("select count(*) from account_postings", Long.class)).isOne();
    }

    @Test
    void theSameTranIdWithOtherContentIsAConflict() {
        post("0000000000000001", 1L, "10.50");

        assertThat(post("0000000000000001", 1L, "10.51").status()).isEqualTo(409);
        assertThat(accounts.findById(1L).orElseThrow().getCurrBal()).isEqualByComparingTo("204.50");
    }

    @Test
    void highOrderDigitsAreDroppedWithoutOnSizeError() {
        Account a = accounts.findById(1L).orElseThrow();
        a.setCurrBal(new BigDecimal("9999999999.99"));
        accounts.save(a);

        assertThat(post("0000000000000003", 1L, "0.02").status()).isEqualTo(201);
        assertThat(accounts.findById(1L).orElseThrow().getCurrBal()).isEqualByComparingTo("0.01");
    }

    @Test
    void missingAccountAndInvalidInputAreRejected() {
        assertThat(post("0000000000000004", 2L, "1.00").status()).isEqualTo(404);
        assertThat(post("0000000000000005", 1L, "1.001").status()).isEqualTo(400);
        assertThat(post("0000000000000006", 1L, "1000000000.00").status()).isEqualTo(400);
        assertThat(jdbc.queryForObject("select count(*) from account_postings", Long.class)).isZero();
    }

    private Reply post(String tranId, long acctId, String amt) {
        String body = "{\"tranId\":\"" + tranId + "\",\"acctId\":" + acctId + ",\"amt\":" + amt + "}";
        return RestClient.create("http://localhost:" + port).post().uri("/internal/v1/postings")
                .headers(h -> h.setBearerAuth(BATCH_TOKEN))
                .contentType(MediaType.APPLICATION_JSON).body(body).exchange((request, response) -> new Reply(
                        response.getStatusCode().value(), JsonMapper.builder().build().readTree(response.getBody())));
    }
}
