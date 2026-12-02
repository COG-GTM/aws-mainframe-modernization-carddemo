package com.carddemo.auth;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.common.security.ServicePrincipal;
import com.carddemo.common.security.ServiceTokenException;
import com.carddemo.common.security.ServiceTokenVerifier;
import com.carddemo.common.security.ServiceTokens;
import com.carddemo.common.testsupport.CarddemoPostgres;
import com.carddemo.common.testsupport.ServiceTokenFixture;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.security.SecureRandom;
import java.security.interfaces.RSAPublicKey;
import java.util.Base64;
import java.util.HexFormat;
import org.assertj.core.api.Assertions;
import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.boot.test.web.server.LocalServerPort;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.json.JsonMapper;

/** {@code POST /oauth2/token} issues short-lived service JWTs; only batch job executions get BATCH (ADR-0008, L37). */
@Tag("g-internal-auth")
@SpringBootTest(webEnvironment = SpringBootTest.WebEnvironment.RANDOM_PORT)
class ServiceTokenEndpointIT {

    private static final SecureRandom RANDOM = new SecureRandom();
    private static final String BATCH_SECRET = generated();
    private static final String CARD_SECRET = generated();
    private static final HttpClient HTTP = HttpClient.newHttpClient();
    private static final JsonMapper JSON = JsonMapper.builder().build();

    @DynamicPropertySource
    static void properties(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "auth");
        registry.add("carddemo.auth.clients.batch.secret", () -> BATCH_SECRET);
        registry.add("carddemo.auth.clients.card.secret", () -> CARD_SECRET);
    }

    @LocalServerPort
    int port;

    private static String generated() {
        byte[] bytes = new byte[24];
        RANDOM.nextBytes(bytes);
        return HexFormat.of().formatHex(bytes);
    }

    private HttpResponse<String> token(String client, String secret, String form) throws Exception {
        String basic = Base64.getEncoder().encodeToString((client + ":" + secret).getBytes(StandardCharsets.UTF_8));
        return HTTP.send(HttpRequest.newBuilder(URI.create("http://localhost:" + port + "/oauth2/token"))
                .header("Authorization", "Basic " + basic)
                .header("Content-Type", "application/x-www-form-urlencoded")
                .POST(HttpRequest.BodyPublishers.ofString(form)).build(), HttpResponse.BodyHandlers.ofString());
    }

    private ServicePrincipal verify(String audience, HttpResponse<String> response) {
        JsonNode body = JSON.readTree(response.body());
        assertThat(body.path("token_type").asString()).isEqualTo("Bearer");
        assertThat(body.path("expires_in").asLong()).isEqualTo(ServiceTokens.MAX_TTL.toSeconds());
        assertThat(response.headers().firstValue("Cache-Control")).hasValue("no-store");
        return ServiceTokenVerifier.forPublicKey((RSAPublicKey) ServiceTokenFixture.keys().getPublic(), audience)
                .verify(body.path("access_token").asString());
    }

    private static void assertError(HttpResponse<String> response, int status, String code) {
        assertThat(response.statusCode()).as(response.body()).isEqualTo(status);
        assertThat(JSON.readTree(response.body()).path("code").asString()).isEqualTo(code);
    }

    @Test
    void serviceClientGetsATokenForItsOwnIdentity() throws Exception {
        HttpResponse<String> response = token("card-service", CARD_SECRET,
                "grant_type=client_credentials&audience=account-service");
        assertThat(response.statusCode()).as(response.body()).isEqualTo(200);
        assertThat(verify("account-service", response))
                .isEqualTo(new ServicePrincipal("card-service", "card-service", null, null));
    }

    @Test
    void tokenIsOnlyValidForItsAudience() throws Exception {
        HttpResponse<String> response = token("card-service", CARD_SECRET,
                "grant_type=client_credentials&audience=account-service");
        Assertions.assertThatThrownBy(() -> verify("transaction-service", response))
                .isInstanceOf(ServiceTokenException.class);
    }

    @Test
    void batchJobExecutionGetsTheBatchIdentity() throws Exception {
        HttpResponse<String> response = token("batch-service", BATCH_SECRET,
                "grant_type=client_credentials&audience=account-service&identity=BATCH&job_name=INTCALC&job_execution_id=42");
        assertThat(response.statusCode()).as(response.body()).isEqualTo(200);
        assertThat(verify("account-service", response))
                .isEqualTo(new ServicePrincipal("batch-service", "BATCH", "INTCALC", 42L));
    }

    @Test
    void batchIdentityNeedsAJobExecution() throws Exception {
        assertError(token("batch-service", BATCH_SECRET,
                "grant_type=client_credentials&audience=account-service&identity=BATCH"), 400, "VALIDATION");
        assertError(token("batch-service", BATCH_SECRET,
                "grant_type=client_credentials&audience=account-service&identity=BATCH&job_execution_id=1"),
                400, "VALIDATION");
        assertError(token("batch-service", BATCH_SECRET,
                "grant_type=client_credentials&audience=account-service&identity=BATCH&job_name=INTCALC"),
                400, "VALIDATION");
        assertError(token("batch-service", BATCH_SECRET,
                "grant_type=client_credentials&audience=account-service&identity=BATCH&job_name=a%20b&job_execution_id=1"),
                400, "VALIDATION");
        assertError(token("batch-service", BATCH_SECRET,
                "grant_type=client_credentials&audience=account-service&job_name=INTCALC"), 400, "VALIDATION");
    }

    @Test
    void onlyBatchServiceMayAskForBatch() throws Exception {
        assertError(token("card-service", CARD_SECRET,
                "grant_type=client_credentials&audience=account-service&identity=BATCH&job_name=INTCALC&job_execution_id=1"),
                403, "NOTAUTH");
    }

    @Test
    void wrongOrUnknownClientCredentialsGet401() throws Exception {
        assertError(token("card-service", generated(), "grant_type=client_credentials&audience=account-service"),
                401, "NOTAUTH");
        assertError(token("account-service", generated(), "grant_type=client_credentials&audience=card-service"),
                401, "NOTAUTH");
    }

    @Test
    void unknownAudienceOrGrantIsRejected() throws Exception {
        assertError(token("card-service", CARD_SECRET, "grant_type=client_credentials&audience=web"),
                400, "VALIDATION");
        assertError(token("card-service", CARD_SECRET, "grant_type=password&audience=account-service"),
                400, "VALIDATION");
    }

    @Test
    void jwksPublishesOnlyThePublicKey() throws Exception {
        HttpResponse<String> response = HTTP.send(HttpRequest.newBuilder(
                URI.create("http://localhost:" + port + "/.well-known/jwks.json")).build(),
                HttpResponse.BodyHandlers.ofString());
        JsonNode key = JSON.readTree(response.body()).path("keys").get(0);
        assertThat(key.path("kty").asString()).isEqualTo("RSA");
        assertThat(key.path("alg").asString()).isEqualTo("RS256");
        assertThat(key.has("d")).isFalse();
    }
}
