package com.carddemo.common.security;

import com.carddemo.common.traceability.NoCobolSource;
import java.nio.charset.StandardCharsets;
import java.time.Clock;
import java.time.Duration;
import java.time.Instant;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.ConcurrentHashMap;
import org.springframework.http.MediaType;
import org.springframework.http.client.SimpleClientHttpRequestFactory;
import org.springframework.util.LinkedMultiValueMap;
import org.springframework.util.MultiValueMap;
import org.springframework.web.client.RestClient;

/**
 * Fetches, caches and refreshes service JWTs from auth-service's client-credentials endpoint (ADR-0008 / architecture
 * §10). A token is reused until {@link #REFRESH_MARGIN} before it expires; {@link #invalidate} drops one after a 401.
 */
@NoCobolSource(reason = "ADR-0008 / architecture §10: service token client for internal callers")
public class ServiceTokenClient {

    static final Duration REFRESH_MARGIN = Duration.ofSeconds(30);
    static final Duration REFRESH_RETRY_BACKOFF = Duration.ofSeconds(10);

    @NoCobolSource(reason = "ADR-0008 / architecture §10: token cache key")
    private record Key(String audience, ServiceCallerIdentity.BatchJob job) {
    }

    @NoCobolSource(reason = "ADR-0008 / architecture §10: cached service token")
    private record Cached(String token, Instant refreshAt, Instant expiresAt) {
    }

    static final Duration CONNECT_TIMEOUT = Duration.ofSeconds(5);
    static final Duration READ_TIMEOUT = Duration.ofSeconds(10);

    private final RestClient http;
    private final String clientId;
    private final String clientSecret;
    private final Clock clock;
    private final Map<Key, Cached> cache = new ConcurrentHashMap<>();

    public ServiceTokenClient(String tokenUri, String clientId, String clientSecret) {
        this(RestClient.builder().baseUrl(tokenUri).requestFactory(timeouts()), clientId, clientSecret,
                Clock.systemUTC());
    }

    ServiceTokenClient(RestClient.Builder http, String clientId, String clientSecret, Clock clock) {
        if (clientId == null || clientId.isBlank() || clientSecret == null || clientSecret.isBlank()) {
            throw new IllegalStateException("carddemo.internal-auth.client-id and client-secret are required");
        }
        this.http = http.build();
        this.clientId = clientId;
        this.clientSecret = clientSecret;
        this.clock = clock;
    }

    /** A hung auth-service fails the caller (e.g. an INTCALC step) instead of blocking it. */
    private static SimpleClientHttpRequestFactory timeouts() {
        SimpleClientHttpRequestFactory factory = new SimpleClientHttpRequestFactory();
        factory.setConnectTimeout(CONNECT_TIMEOUT);
        factory.setReadTimeout(READ_TIMEOUT);
        return factory;
    }

    public String clientId() {
        return clientId;
    }

    /** A valid token for {@code audience}; a {@code BATCH} token when {@code job} is present. */
    public String token(String audience, Optional<ServiceCallerIdentity.BatchJob> job) {
        Key key = new Key(audience, job.orElse(null));
        Cached cached = cache.get(key);
        if (cached == null || !clock.instant().isBefore(cached.refreshAt())) {
            try {
                cached = fetch(key);
            } catch (RuntimeException e) {
                // an early refresh that fails keeps a still-valid token in use instead of failing the caller
                Instant failed = clock.instant();
                if (cached != null && failed.isBefore(cached.expiresAt())) {
                    Instant retryAt = failed.plus(REFRESH_RETRY_BACKOFF);
                    cache.put(key, new Cached(cached.token(),
                            retryAt.isBefore(cached.expiresAt()) ? retryAt : cached.expiresAt(), cached.expiresAt()));
                    return cached.token();
                }
                throw e;
            }
            Instant now = clock.instant();
            // finished batch job executions leave their tokens behind: drop every expired entry, not only this key's;
            // tokens still valid stay as a fallback should their own refresh fail
            cache.values().removeIf(c -> !now.isBefore(c.expiresAt()));
            cache.put(key, cached);
        }
        return cached.token();
    }

    int cachedTokens() {
        return cache.size();
    }

    public void invalidate(String audience, Optional<ServiceCallerIdentity.BatchJob> job) {
        cache.remove(new Key(audience, job.orElse(null)));
    }

    /** A {@code BATCH} token is cached no longer than its job execution runs. */
    public void forgetJobExecution(long jobExecutionId) {
        cache.keySet().removeIf(k -> k.job() != null && k.job().executionId() == jobExecutionId);
    }

    private Cached fetch(Key key) {
        MultiValueMap<String, String> form = new LinkedMultiValueMap<>();
        form.add("grant_type", "client_credentials");
        form.add("audience", key.audience());
        if (key.job() != null) {
            form.add("identity", ServiceTokens.BATCH);
            form.add("job_name", key.job().name());
            form.add("job_execution_id", Long.toString(key.job().executionId()));
        }
        Instant requested = clock.instant();
        Map<?, ?> body = http.post()
                .headers(h -> h.setBasicAuth(clientId, clientSecret, StandardCharsets.UTF_8))
                .contentType(MediaType.APPLICATION_FORM_URLENCODED)
                .body(form)
                .retrieve()
                .body(Map.class);
        if (body == null || !(body.get("access_token") instanceof String token)
                || !(body.get("expires_in") instanceof Number expiresIn)) {
            throw new IllegalStateException("Client-credentials response without access_token/expires_in");
        }
        Duration ttl = Duration.ofSeconds(expiresIn.longValue());
        Duration margin = ttl.compareTo(REFRESH_MARGIN.multipliedBy(2)) > 0 ? REFRESH_MARGIN : ttl.dividedBy(2);
        return new Cached(token, requested.plus(ttl).minus(margin), requested.plus(ttl));
    }
}
