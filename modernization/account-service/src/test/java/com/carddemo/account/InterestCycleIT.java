package com.carddemo.account;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.account.domain.Account;
import com.carddemo.account.domain.AccountRepository;
import com.carddemo.common.testsupport.CarddemoPostgres;
import com.carddemo.common.testsupport.ServiceTokenFixture;
import java.math.BigDecimal;
import java.util.List;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.boot.test.system.CapturedOutput;
import org.springframework.boot.test.system.OutputCaptureExtension;
import org.springframework.boot.test.web.server.LocalServerPort;
import org.springframework.http.MediaType;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;
import org.springframework.web.client.RestClient;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.json.JsonMapper;

/** CBACT04C 1050-UPDATE-ACCOUNT through {@code POST /internal/v1/interest-cycles}, one cycle per account and month. */
@SpringBootTest(webEnvironment = SpringBootTest.WebEnvironment.RANDOM_PORT)
@ExtendWith(OutputCaptureExtension.class)
class InterestCycleIT {

    @DynamicPropertySource
    static void database(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "account");
    }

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
        jdbc.execute("TRUNCATE interest_cycles, accounts");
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
    void addsTheInterestAndResetsTheCycleTotals() {
        Reply r = post(1L, "2022071800", "2.42");

        assertThat(r.status()).isEqualTo(201);
        assertThat(r.body().path("acctId").asString()).isEqualTo("00000000001");
        assertThat(r.body().path("cycleMonth").asString()).isEqualTo("202207");
        assertThat(r.body().path("currBalAfter").decimalValue()).isEqualByComparingTo("196.42");
        Account a = accounts.findById(1L).orElseThrow();
        assertThat(a.getCurrBal()).isEqualByComparingTo("196.42");
        assertThat(a.getCurrCycCredit()).isEqualByComparingTo("0");
        assertThat(a.getCurrCycDebit()).isEqualByComparingTo("0");
        assertThat(a.getCreditLimit()).isEqualByComparingTo("2020.00");
    }

    @Test
    void replayWithTheSamePARMReturnsTheStoredCycleWithoutChargingAgain() {
        post(1L, "2022071800", "2.42");
        Reply replay = post(1L, "2022071800", "2.42");

        assertThat(replay.status()).isEqualTo(200);
        assertThat(replay.body().path("applied").asBoolean()).isFalse();
        assertThat(accounts.findById(1L).orElseThrow().getCurrBal()).isEqualByComparingTo("196.42");
    }

    @Test
    void anotherPARMDateOfTheSameMonthIsAConflict() {
        post(1L, "2022071800", "2.42");

        assertThat(post(1L, "2022072500", "2.42").status()).isEqualTo(409);
        assertThat(post(1L, "2022071800", "9.99").status()).isEqualTo(409);
        assertThat(accounts.findById(1L).orElseThrow().getCurrBal()).isEqualByComparingTo("196.42");
        assertThat(post(1L, "2022081800", "1.00").status()).as("next month").isEqualTo(201);
    }

    @Test
    void zeroInterestStillResetsTheCycleTotals() {
        assertThat(post(1L, "2022071800", "0").status()).isEqualTo(201);

        Account a = accounts.findById(1L).orElseThrow();
        assertThat(a.getCurrBal()).isEqualByComparingTo("194.00");
        assertThat(a.getCurrCycCredit()).isEqualByComparingTo("0");
    }

    @Test
    void missingAccountAndInvalidInputAreRejected() {
        assertThat(post(2L, "2022071800", "1.00").status()).isEqualTo(404);
        for (List<String> bad : List.of(List.of("2022131800", "1.00"), List.of("20220718", "1.001"),
                List.of("2022071800", "1000000000.00"), List.of("2022071800", "1E+999999999"),
                List.of("JULY", "1.00"))) {
            assertThat(post(1L, bad.get(0), bad.get(1)).status()).as(bad.toString()).isEqualTo(400);
        }
        assertThat(jdbc.queryForObject("select count(*) from interest_cycles", Long.class)).isZero();
        assertThat(accounts.findById(1L).orElseThrow().getCurrBal()).isEqualByComparingTo("194.00");
    }

    @Test
    void onlyARunningBatchJobMayApplyInterest() {
        String audience = "account-service";
        for (String token : new String[] {null, ServiceTokenFixture.expired(audience, "BATCH"),
                ServiceTokenFixture.valid("card-service", "BATCH"), ServiceTokenFixture.foreignKey(audience, "BATCH"),
                ServiceTokenFixture.forgedBatch(audience), ServiceTokenFixture.unnamedBatchJob(audience),
                ServiceTokenFixture.endUser(audience)}) {
            Reply r = post(token, 1L, "2022071800", "2.42");
            assertThat(r.status()).isEqualTo(401);
            assertThat(r.body().path("code").asString()).isEqualTo("NOTAUTH");
        }
        for (String caller : List.of("batch-service", "card-service", "transaction-service", "auth-service")) {
            assertThat(post(ServiceTokenFixture.valid(audience, caller), 1L, "2022071800", "2.42").status())
                    .as("wrong identity " + caller).isEqualTo(403);
        }
        assertThat(jdbc.queryForObject("select count(*) from interest_cycles", Long.class)).isZero();
        assertThat(accounts.findById(1L).orElseThrow().getCurrBal()).isEqualByComparingTo("194.00");
    }

    @Test
    void eachInternalCallIsLoggedWithItsJob(CapturedOutput output) {
        post(1L, "2022071800", "0");
        assertThat(output).contains("Internal call POST /internal/v1/interest-cycles from batch-service as BATCH job="
                + ServiceTokenFixture.JOB + " jobExecutionId=1");
    }

    @Test
    void openApiSpecDeclaresTheServiceToken() {
        JsonNode spec = RestClient.create("http://localhost:" + port).get().uri("/v3/api-docs")
                .exchange((request, response) -> JsonMapper.builder().build().readTree(response.getBody()));
        assertThat(spec.at("/paths/~1internal~1v1~1interest-cycles/post/security/0").has("serviceToken")).isTrue();
        assertThat(spec.at("/components/securitySchemes/serviceToken/scheme").asString()).isEqualTo("bearer");
    }

    private Reply post(long acctId, String parmDate, String totalInterest) {
        return post(ServiceTokenFixture.valid("account-service", "BATCH"), acctId, parmDate, totalInterest);
    }

    private Reply post(String token, long acctId, String parmDate, String totalInterest) {
        String body = "{\"acctId\":" + acctId + ",\"parmDate\":\"" + parmDate + "\",\"totalInterest\":" + totalInterest
                + "}";
        return RestClient.create("http://localhost:" + port).post().uri("/internal/v1/interest-cycles")
                .contentType(MediaType.APPLICATION_JSON)
                .headers(h -> {
                    if (token != null) {
                        h.setBearerAuth(token);
                    }
                })
                .body(body).exchange((request, response) -> new Reply(
                        response.getStatusCode().value(), JsonMapper.builder().build().readTree(response.getBody())));
    }
}
