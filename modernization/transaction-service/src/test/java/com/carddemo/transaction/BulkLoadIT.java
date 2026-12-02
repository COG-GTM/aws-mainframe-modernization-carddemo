package com.carddemo.transaction;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.common.testsupport.CarddemoPaths;
import com.carddemo.common.security.ServiceTokens;
import com.carddemo.common.testsupport.CarddemoPostgres;
import com.carddemo.common.testsupport.ServiceTokenFixture;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.time.LocalDateTime;
import java.util.Base64;
import java.util.List;
import java.util.Map;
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

/** batch-service's REPRO into TRANSACT (COMBTRAN, CBIMPORT) and TRANBKP's unload and keyed delete over {@code /internal/v1}. */
@SpringBootTest(webEnvironment = SpringBootTest.WebEnvironment.RANDOM_PORT)
class BulkLoadIT {

    @DynamicPropertySource
    static void database(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "transaction");
        registry.add("carddemo.copybook-dir", () -> CarddemoPaths.find("app/cpy").toString());
    }

    @LocalServerPort
    int port;

    @Autowired
    JdbcTemplate jdbc;

    RestClient client() {
        return RestClient.builder().baseUrl("http://localhost:" + port)
                .defaultHeaders(h -> h.setBearerAuth(ServiceTokenFixture.valid("transaction-service", ServiceTokens.BATCH)))
                .build();
    }

    /** A DALYTRAN sample line (the TRAN-RECORD layout) under transaction id {@code id}. */
    static String tran(int sample, String id) throws Exception {
        List<String> lines = Files.readAllLines(CarddemoPaths.find("app/data/ASCII/dailytran.txt"),
                StandardCharsets.ISO_8859_1);
        String line = (lines.get(sample) + " ".repeat(350)).substring(0, 350);
        return id + line.substring(16);
    }

    static String b64(String record) {
        return Base64.getEncoder().encodeToString(record.getBytes(StandardCharsets.ISO_8859_1));
    }

    JsonNode load(String... records) {
        return client().post().uri("/internal/v1/bulk-loads/transactions").contentType(MediaType.APPLICATION_JSON)
                .body(Map.of("records", java.util.Arrays.stream(records).map(BulkLoadIT::b64).toList()))
                .retrieve().body(JsonNode.class);
    }

    @BeforeEach
    void clear() {
        jdbc.execute("TRUNCATE transactions");
    }

    @Test
    void loadKeepsExistingKeysAndAReplayChangesNothing() throws Exception {
        String one = tran(0, "0000000000000001");
        String two = tran(1, "0000000000000002");

        JsonNode first = load(one, two);
        JsonNode replay = load(two, tran(2, "0000000000000001"));

        assertThat(first.path("inserted").asInt()).isEqualTo(2);
        assertThat(first.path("duplicateKeys")).isEmpty();
        assertThat(replay.path("inserted").asInt()).isZero();
        assertThat(replay.path("duplicateKeys").size()).isEqualTo(2);
        assertThat(jdbc.queryForObject("SELECT count(*) FROM transactions", Long.class)).isEqualTo(2);
        // rule S: the parsed copy of TRAN-ORIG-TS
        assertThat(jdbc.queryForObject("SELECT orig_at FROM transactions WHERE tran_id = '0000000000000001'",
                LocalDateTime.class)).isNotNull();
    }

    @Test
    void unloadReturnsTheRowsInKeyOrderAndDeleteRemovesOnlyThoseKeys() throws Exception {
        String one = tran(0, "0000000000000001");
        String three = tran(2, "0000000000000003");
        load(three, one);

        JsonNode unloaded = client().get().uri("/internal/v1/bulk-loads/transactions").retrieve().body(JsonNode.class);
        List<String> records = unloaded.path("records").valueStream()
                .map(n -> new String(Base64.getDecoder().decode(n.asString()), StandardCharsets.ISO_8859_1)).toList();
        assertThat(records).containsExactly(one, three);

        load(tran(1, "0000000000000002"));
        Map<String, List<String>> backup = Map.of("records", records.stream().map(BulkLoadIT::b64).toList());
        JsonNode deleted = client().post().uri("/internal/v1/bulk-loads/transactions/delete")
                .contentType(MediaType.APPLICATION_JSON).body(backup).retrieve().body(JsonNode.class);
        JsonNode replay = client().post().uri("/internal/v1/bulk-loads/transactions/delete")
                .contentType(MediaType.APPLICATION_JSON).body(backup).retrieve().body(JsonNode.class);

        assertThat(deleted.path("deleted").asInt()).isEqualTo(2);
        assertThat(replay.path("deleted").asInt()).isZero();
        assertThat(jdbc.queryForList("SELECT tran_id FROM transactions", String.class))
                .containsExactly("0000000000000002");
    }

    @Test
    void theDisclosureGroupsAreTruncatedForDiscgrpAndOnlyBatchOutputsAreUnloaded() throws Exception {
        jdbc.execute("DELETE FROM disclosure_groups");
        String line = Files.readAllLines(CarddemoPaths.find("app/data/ASCII/discgrp.txt"), StandardCharsets.ISO_8859_1)
                .get(0);
        String group = (line + " ".repeat(50)).substring(0, 50);
        JsonNode loaded = client().post().uri("/internal/v1/bulk-loads/disclosure_groups")
                .contentType(MediaType.APPLICATION_JSON).body(Map.of("records", List.of(b64(group))))
                .retrieve().body(JsonNode.class);
        assertThat(loaded.path("inserted").asInt()).isEqualTo(1);

        JsonNode truncated = client().post().uri("/internal/v1/bulk-loads/disclosure_groups/truncate")
                .retrieve().body(JsonNode.class);

        assertThat(truncated.path("deleted").asInt()).isEqualTo(1);
        assertThat(jdbc.queryForObject("SELECT count(*) FROM disclosure_groups", Long.class)).isZero();
        Integer transactions = client().post().uri("/internal/v1/bulk-loads/transactions/truncate")
                .exchange((req, res) -> res.getStatusCode().value());
        assertThat(transactions).isEqualTo(404);
        JsonNode balances = client().get().uri("/internal/v1/bulk-loads/tran_cat_balances").retrieve()
                .body(JsonNode.class);
        assertThat(balances.path("records").isArray()).isTrue();
        Integer groups = client().get().uri("/internal/v1/bulk-loads/disclosure_groups")
                .exchange((req, res) -> res.getStatusCode().value());
        assertThat(groups).isEqualTo(404);
    }

    @Test
    void anotherServicesTableIsNotFound() {
        Integer status = client().post().uri("/internal/v1/bulk-loads/cards").contentType(MediaType.APPLICATION_JSON)
                .body(Map.of("records", List.of())).exchange((req, res) -> res.getStatusCode().value());
        assertThat(status).isEqualTo(404);
    }
}
