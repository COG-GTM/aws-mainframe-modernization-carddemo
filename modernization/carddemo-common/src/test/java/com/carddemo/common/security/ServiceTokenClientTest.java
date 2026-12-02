package com.carddemo.common.security;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import com.sun.net.httpserver.HttpServer;
import java.net.InetSocketAddress;
import java.nio.charset.StandardCharsets;
import java.security.SecureRandom;
import java.time.Clock;
import java.time.Duration;
import java.time.Instant;
import java.time.ZoneOffset;
import java.util.ArrayList;
import java.util.Base64;
import java.util.HexFormat;
import java.util.List;
import java.util.Optional;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.web.client.RestClient;
import org.springframework.web.client.RestClientException;

/** The shared caller client fetches, caches and refreshes service tokens (ADR-0008 / architecture §10). */
class ServiceTokenClientTest {

    private final String secret = HexFormat.of().formatHex(new SecureRandom().generateSeed(24));
    private final AtomicInteger issued = new AtomicInteger();
    private final List<String> forms = new ArrayList<>();
    private final List<String> authorizations = new ArrayList<>();
    private final AtomicReference<Instant> now = new AtomicReference<>(Instant.parse("2026-01-01T00:00:00Z"));
    private final AtomicBoolean authDown = new AtomicBoolean();
    private final AtomicInteger refreshAttempts = new AtomicInteger();
    private HttpServer server;

    @BeforeEach
    void start() throws Exception {
        server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        server.createContext("/oauth2/token", exchange -> {
            refreshAttempts.incrementAndGet();
            if (authDown.get()) {
                exchange.sendResponseHeaders(503, -1);
                exchange.close();
                return;
            }
            authorizations.add(exchange.getRequestHeaders().getFirst("Authorization"));
            forms.add(new String(exchange.getRequestBody().readAllBytes(), StandardCharsets.UTF_8));
            byte[] body = ("{\"access_token\":\"t" + issued.incrementAndGet()
                    + "\",\"token_type\":\"Bearer\",\"expires_in\":300}").getBytes(StandardCharsets.UTF_8);
            exchange.getResponseHeaders().add("Content-Type", "application/json");
            exchange.sendResponseHeaders(200, body.length);
            exchange.getResponseBody().write(body);
            exchange.close();
        });
        server.start();
    }

    @AfterEach
    void stop() {
        server.stop(0);
    }

    private ServiceTokenClient client() {
        Clock clock = new Clock() {
            @Override
            public ZoneOffset getZone() {
                return ZoneOffset.UTC;
            }

            @Override
            public Clock withZone(java.time.ZoneId zone) {
                return this;
            }

            @Override
            public Instant instant() {
                return now.get();
            }
        };
        return new ServiceTokenClient(RestClient.builder()
                .baseUrl("http://127.0.0.1:" + server.getAddress().getPort() + "/oauth2/token"),
                "batch-service", secret, clock);
    }

    @Test
    void cachesUntilShortlyBeforeExpiryThenRefreshes() {
        ServiceTokenClient client = client();
        assertThat(client.token("account-service", Optional.empty())).isEqualTo("t1");
        now.set(now.get().plus(Duration.ofSeconds(260)));
        assertThat(client.token("account-service", Optional.empty())).isEqualTo("t1");
        now.set(now.get().plus(Duration.ofSeconds(15)));
        assertThat(client.token("account-service", Optional.empty())).isEqualTo("t2");
        assertThat(authorizations.get(0)).isEqualTo("Basic " + Base64.getEncoder()
                .encodeToString(("batch-service:" + secret).getBytes(StandardCharsets.UTF_8)));
        assertThat(forms.get(0)).contains("grant_type=client_credentials", "audience=account-service")
                .doesNotContain("identity");
    }

    @Test
    void aFailedEarlyRefreshKeepsUsingTheUnexpiredToken() {
        ServiceTokenClient client = client();
        assertThat(client.token("account-service", Optional.empty())).isEqualTo("t1");
        authDown.set(true);
        now.set(now.get().plus(Duration.ofSeconds(275)));
        assertThat(client.token("account-service", Optional.empty())).isEqualTo("t1");
        int attempts = refreshAttempts.get();
        now.set(now.get().plus(Duration.ofSeconds(5)));
        assertThat(client.token("account-service", Optional.empty())).isEqualTo("t1");
        assertThat(refreshAttempts).as("no new refresh within the backoff").hasValue(attempts);
        now.set(now.get().plus(Duration.ofSeconds(8)));
        assertThat(client.token("account-service", Optional.empty())).isEqualTo("t1");
        assertThat(refreshAttempts).hasValue(attempts + 1);
        now.set(now.get().plus(Duration.ofSeconds(10)));
        assertThat(client.token("account-service", Optional.empty())).isEqualTo("t1");
        assertThat(refreshAttempts).hasValue(attempts + 2);
        // the backoff after a failure 2s before expiry is capped at expiry: the expired token is never handed out
        now.set(now.get().plus(Duration.ofSeconds(2)));
        assertThatThrownBy(() -> client.token("account-service", Optional.empty()))
                .isInstanceOf(RestClientException.class);
        authDown.set(false);
        assertThat(client.token("account-service", Optional.empty())).isEqualTo("t2");
    }

    @Test
    void batchJobTokensAreCachedPerJobExecutionAndAudience() {
        ServiceTokenClient client = client();
        assertThat(client.token("account-service", job(7))).isEqualTo("t1");
        assertThat(client.token("account-service", job(7))).isEqualTo("t1");
        assertThat(client.token("account-service", job(8))).isEqualTo("t2");
        assertThat(client.token("card-service", job(7))).isEqualTo("t3");
        assertThat(forms.get(0)).contains("identity=BATCH", "job_name=INTCALC", "job_execution_id=7");
    }

    @Test
    void anotherKeysFetchKeepsTokensThatAreDueForRefreshButStillValid() {
        ServiceTokenClient client = client();
        client.token("card-service", Optional.empty());
        now.set(now.get().plus(Duration.ofSeconds(280)));
        client.token("account-service", Optional.empty());
        assertThat(client.cachedTokens()).isEqualTo(2);
    }

    @Test
    void tokensOfFinishedJobExecutionsAreEvicted() {
        ServiceTokenClient client = client();
        for (long job = 1; job <= 5; job++) {
            client.token("account-service", job(job));
        }
        assertThat(client.cachedTokens()).isEqualTo(5);
        now.set(now.get().plus(Duration.ofMinutes(10)));
        client.token("account-service", job(6));
        assertThat(client.cachedTokens()).isEqualTo(1);
    }

    @Test
    void endedJobExecutionsForgetTheirTokens() {
        ServiceTokenClient client = client();
        client.token("account-service", job(7));
        client.token("account-service", job(8));
        client.forgetJobExecution(7);
        assertThat(client.cachedTokens()).isEqualTo(1);
        assertThat(client.token("account-service", job(7))).isEqualTo("t3");
    }

    private static Optional<ServiceCallerIdentity.BatchJob> job(long executionId) {
        return Optional.of(new ServiceCallerIdentity.BatchJob("INTCALC", executionId));
    }

    @Test
    void invalidateForcesANewToken() {
        ServiceTokenClient client = client();
        client.token("account-service", Optional.empty());
        client.invalidate("account-service", Optional.empty());
        assertThat(client.token("account-service", Optional.empty())).isEqualTo("t2");
    }

    @Test
    void interceptorResendsTheCallWithAFreshTokenAfterA401() {
        List<String> seen = new ArrayList<>();
        server.createContext("/internal/v1/thing", exchange -> {
            String bearer = exchange.getRequestHeaders().getFirst("Authorization");
            seen.add(bearer + " " + new String(exchange.getRequestBody().readAllBytes(), StandardCharsets.UTF_8));
            exchange.sendResponseHeaders("Bearer t1".equals(bearer) ? 401 : 204, -1);
            exchange.close();
        });
        RestClient internal = RestClient.builder()
                .baseUrl("http://127.0.0.1:" + server.getAddress().getPort())
                .requestInterceptor(new ServiceTokenInterceptor(client(), "account-service", ServiceCallerIdentity.SERVICE))
                .build();

        int status = internal.post().uri("/internal/v1/thing").body("payload").retrieve().toBodilessEntity()
                .getStatusCode().value();

        assertThat(status).isEqualTo(204);
        assertThat(seen).containsExactly("Bearer t1 payload", "Bearer t2 payload");
        assertThat(issued).hasValue(2);
    }
}
