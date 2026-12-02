package com.carddemo.transaction;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.common.testsupport.CarddemoPostgres;
import com.carddemo.common.testsupport.ServiceTokenFixture;
import com.carddemo.transaction.domain.TranCatBalance;
import com.carddemo.transaction.domain.TranCatBalanceId;
import com.carddemo.transaction.domain.TranCatBalanceRepository;
import com.carddemo.transaction.domain.TransactionRepository;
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

/**
 * CBTRN02C 2700-UPDATE-TCATBAL + 2900-WRITE-TRANSACTION-FILE through {@code /internal/v1/postings}: TCATBALF, TRANSACT
 * and the outbox row in one transaction, once per TRAN-ID.
 */
@SpringBootTest(webEnvironment = SpringBootTest.WebEnvironment.RANDOM_PORT)
class TransactionPostingIT {

    static final String ORIG = "2022-06-10 19:27:53.000000";
    static final String PROC = "2022-07-18-00.00.00.000000";

    @DynamicPropertySource
    static void database(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "transaction");
    }

    private static final String BATCH_TOKEN = ServiceTokenFixture.valid("transaction-service", "BATCH");

    @LocalServerPort
    int port;

    @Autowired
    JdbcTemplate jdbc;

    @Autowired
    TranCatBalanceRepository balances;

    @Autowired
    TransactionRepository transactions;

    record Reply(int status, JsonNode body) {
    }

    @BeforeEach
    void clear() {
        jdbc.execute("TRUNCATE posting_outbox, transactions, tran_cat_balances");
        TranCatBalance b = new TranCatBalance(new TranCatBalanceId(1L, "01", (short) 1));
        b.setBalance(new BigDecimal("100.00"));
        balances.save(b);
    }

    @Test
    void updatesTheBalanceWritesTheTransactionAndTheOutboxRow() {
        Reply r = post("0000000000000001", 1, "01", 1, "25.25", PROC);

        assertThat(r.status()).isEqualTo(201);
        assertThat(r.body().path("tcatbalCreated").asBoolean()).isFalse();
        assertThat(r.body().path("tcatbalAfter").decimalValue()).isEqualByComparingTo("125.25");
        assertThat(balance(1, "01", 1)).isEqualByComparingTo("125.25");
        assertThat(transactions.findById("0000000000000001").orElseThrow().getProcTs()).isEqualTo(PROC);
        assertThat(jdbc.queryForObject("select event_type from posting_outbox where published_at is null",
                String.class)).isEqualTo("TransactionPosted");
    }

    @Test
    void aMissingCategoryBalanceIsCreatedAtZeroFirst() {
        Reply r = post("0000000000000002", 1, "02", 5, "-3.10", PROC);

        assertThat(r.status()).isEqualTo(201);
        assertThat(r.body().path("tcatbalCreated").asBoolean()).isTrue();
        assertThat(balance(1, "02", 5)).isEqualByComparingTo("-3.10");
    }

    @Test
    void aReplayReturnsTheStoredResultAndKeepsTheFirstProcTs() {
        post("0000000000000001", 1, "01", 1, "25.25", PROC);
        assertThat(jdbc.queryForObject("select count(*) from posting_outbox", Long.class)).isOne();
        Reply replay = post("0000000000000001", 1, "01", 1, "25.25", "2022-07-19-01.02.03.040000");

        assertThat(replay.status()).isEqualTo(200);
        assertThat(replay.body().path("applied").asBoolean()).isFalse();
        assertThat(balance(1, "01", 1)).isEqualByComparingTo("125.25");
        assertThat(transactions.findById("0000000000000001").orElseThrow().getProcTs()).isEqualTo(PROC);
        assertThat(get("0000000000000001").status()).isEqualTo(200);
    }

    @Test
    void otherContentForAPostedTranIdOrAnExistingTransactionIsAConflict() {
        post("0000000000000001", 1, "01", 1, "25.25", PROC);

        assertThat(post("0000000000000001", 1, "01", 1, "25.26", PROC).status()).isEqualTo(409);
        jdbc.execute("DELETE FROM posting_outbox");
        assertThat(post("0000000000000001", 1, "01", 1, "25.25", PROC).status()).as("TRANSACT status 22")
                .isEqualTo(409);
        assertThat(balance(1, "01", 1)).isEqualByComparingTo("125.25");
    }

    @Test
    void theSameTranIdFromAnotherDalytranRecordIsADuplicateWriteAndChangesNothing() {
        post("0000000000000001", 1, "01", 1, "25.25", PROC, 1);

        Reply duplicate = post("0000000000000001", 1, "01", 1, "25.25", PROC, 2);

        assertThat(duplicate.status()).as("CBTRN02C 2900-WRITE-TRANSACTION-FILE status 22").isEqualTo(409);
        assertThat(balance(1, "01", 1)).isEqualByComparingTo("125.25");
        assertThat(jdbc.queryForObject("select count(*) from transactions", Long.class)).isOne();
        assertThat(jdbc.queryForObject("select source_record_seq from posting_outbox", Integer.class)).isOne();
        assertThat(post("0000000000000001", 1, "01", 1, "25.25", PROC, 1).status()).as("restart replay")
                .isEqualTo(200);
    }

    @Test
    void highOrderDigitsOfTheBalanceAreDropped() {
        TranCatBalance b = balances.findById(new TranCatBalanceId(1L, "01", (short) 1)).orElseThrow();
        b.setBalance(new BigDecimal("999999999.99"));
        balances.save(b);

        assertThat(post("0000000000000003", 1, "01", 1, "0.02", PROC).status()).isEqualTo(201);
        assertThat(balance(1, "01", 1)).isEqualByComparingTo("0.01");
    }

    @Test
    void anUnpostedTranIdIsNotFoundAndInvalidInputIsRejected() {
        assertThat(get("0000000000000009").status()).isEqualTo(404);
        assertThat(post("0000000000000004", 1, "01", 1, "1.001", PROC).status()).isEqualTo(400);
        assertThat(post("0000000000000005", 1, "01", 1, "1.00", "short").status()).isEqualTo(400);
        assertThat(jdbc.queryForObject("select count(*) from transactions", Long.class)).isZero();
    }

    private BigDecimal balance(long acct, String type, int cat) {
        return balances.findById(new TranCatBalanceId(acct, type, (short) cat)).orElseThrow().getBalance();
    }

    private Reply post(String tranId, long acctId, String type, int cat, String amt, String procTs) {
        return post(tranId, acctId, type, cat, amt, procTs, 1);
    }

    private Reply post(String tranId, long acctId, String type, int cat, String amt, String procTs, int recordSeq) {
        String body = "{\"tranId\":\"" + tranId + "\",\"acctId\":" + acctId + ",\"typeCd\":\"" + type
                + "\",\"catCd\":" + cat + ",\"source\":\"POS TERM\",\"description\":\"Purchase\",\"amt\":" + amt
                + ",\"merchantId\":800000000,\"merchantName\":\"Shop\",\"merchantCity\":\"Town\","
                + "\"merchantZip\":\"12345\",\"cardNum\":\"4859452612877065\",\"origTs\":\"" + ORIG
                + "\",\"procTs\":\"" + procTs + "\",\"sourceInstance\":7,\"sourceRecordSeq\":" + recordSeq + "}";
        return RestClient.create("http://localhost:" + port).post().uri("/internal/v1/postings")
                .headers(h -> h.setBearerAuth(BATCH_TOKEN))
                .contentType(MediaType.APPLICATION_JSON).body(body).exchange((request, response) -> new Reply(
                        response.getStatusCode().value(), JsonMapper.builder().build().readTree(response.getBody())));
    }

    private Reply get(String tranId) {
        return RestClient.create("http://localhost:" + port).get().uri("/internal/v1/postings/" + tranId)
                .headers(h -> h.setBearerAuth(BATCH_TOKEN))
                .exchange((request, response) -> new Reply(response.getStatusCode().value(),
                        JsonMapper.builder().build().readTree(response.getBody())));
    }
}
