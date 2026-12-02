package com.carddemo.auth.service;

import com.carddemo.common.error.CicsResp;
import com.carddemo.common.error.CicsRespException;
import com.carddemo.common.security.ServiceTokens;
import com.carddemo.common.traceability.NoCobolSource;
import com.nimbusds.jose.jwk.JWKSet;
import com.nimbusds.jose.jwk.source.ImmutableJWKSet;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.time.Clock;
import java.time.Duration;
import java.time.Instant;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.UUID;
import org.springframework.security.oauth2.jose.jws.SignatureAlgorithm;
import org.springframework.security.oauth2.jwt.JwsHeader;
import org.springframework.security.oauth2.jwt.JwtClaimsSet;
import org.springframework.security.oauth2.jwt.JwtEncoderParameters;
import org.springframework.security.oauth2.jwt.NimbusJwtEncoder;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Component;

/**
 * Client-credentials grant for service JWTs (ADR-0008 / architecture §10): authenticates a service client against the
 * secrets from env, and issues a short-lived token for one audience. The identity is the client id; only the
 * batch-service client, for a named job execution, gets {@code BATCH} (L37).
 */
@Component
@NoCobolSource(reason = "ADR-0008 / architecture §10: client-credentials issuance of service JWTs")
public class ServiceTokenIssuer {

    static final int MIN_SECRET_LENGTH = 32;

    /** An issued token and its lifetime. */
    @NoCobolSource(reason = "ADR-0008 / architecture §10: issued service JWT")
    public record Issued(String token, Duration ttl) {
    }

    private final Map<String, byte[]> secretDigests = new HashMap<>();
    private final NimbusJwtEncoder encoder;
    private final String keyId;
    /** Callers refresh 30 seconds before expiry, so shorter tokens would be fetched again on every call. */
    static final Duration MIN_TTL = Duration.ofMinutes(1);

    private final Duration ttl;
    private final Clock clock;

    @Autowired
    public ServiceTokenIssuer(AuthServiceProperties properties, ServiceSigningKey key) {
        this(properties, key, Clock.systemUTC());
    }

    ServiceTokenIssuer(AuthServiceProperties properties, ServiceSigningKey key, Clock clock) {
        Map<String, AuthServiceProperties.Client> clients = properties.clients() == null ? Map.of() : properties.clients();
        clients.forEach((name, client) -> {
            String clientId = name.endsWith("-service") ? name : name + "-service";
            if (!ServiceTokens.SERVICES.contains(clientId)) {
                throw new IllegalStateException("carddemo.auth.clients." + name + ": unknown service " + clientId);
            }
            if (client == null || client.secret() == null || client.secret().length() < MIN_SECRET_LENGTH) {
                throw new IllegalStateException("carddemo.auth.clients." + name + ".secret must have at least "
                        + MIN_SECRET_LENGTH + " characters");
            }
            secretDigests.put(clientId, sha256(client.secret()));
        });
        this.ttl = properties.serviceTokenTtl() == null ? ServiceTokens.MAX_TTL : properties.serviceTokenTtl();
        if (ttl.compareTo(MIN_TTL) < 0 || ttl.compareTo(ServiceTokens.MAX_TTL) > 0) {
            throw new IllegalStateException("carddemo.auth.service-token-ttl must be between 1 and 5 minutes");
        }
        this.encoder = new NimbusJwtEncoder(new ImmutableJWKSet<>(new JWKSet(key.rsaKey())));
        this.keyId = key.rsaKey().getKeyID();
        this.clock = clock;
    }

    /** Constant-time check of a client's secret; unknown clients and wrong secrets are indistinguishable. */
    public boolean authenticate(String clientId, String secret) {
        byte[] expected = clientId == null ? null : secretDigests.get(clientId);
        byte[] given = sha256(secret == null ? "" : secret);
        return MessageDigest.isEqual(expected == null ? new byte[given.length] : expected, given) && expected != null;
    }

    /**
     * Issues a token for an authenticated client. {@code identity} is null (the client id) or {@code BATCH}, which
     * needs the batch-service client and a named job execution with a positive id.
     */
    public Issued issue(String clientId, String audience, String identity, String jobName, Long jobExecutionId) {
        if (audience == null || !ServiceTokens.SERVICES.contains(audience)) {
            throw new CicsRespException(CicsResp.VALIDATION, "Unknown audience", null, null);
        }
        boolean batch = ServiceTokens.BATCH.equals(identity);
        if (identity != null && !batch && !identity.equals(clientId)) {
            throw new CicsRespException(CicsResp.NOTAUTH, "Identity not allowed for this client", null, null);
        }
        if (batch && !ServiceTokens.BATCH_CLIENT.equals(clientId)) {
            throw new CicsRespException(CicsResp.NOTAUTH, "Only batch-service job executions get the BATCH identity", null, null);
        }
        if (batch && (jobExecutionId == null || jobExecutionId <= 0 || !ServiceTokens.isJobName(jobName))) {
            throw new CicsRespException(CicsResp.VALIDATION,
                    "job_name and job_execution_id are required for the BATCH identity", null, null);
        }
        if (!batch && (jobExecutionId != null || jobName != null)) {
            throw new CicsRespException(CicsResp.VALIDATION,
                    "job_name and job_execution_id are only allowed with the BATCH identity", null, null);
        }
        Instant now = clock.instant();
        JwtClaimsSet.Builder claims = JwtClaimsSet.builder()
                .issuer(ServiceTokens.ISSUER)
                .subject(clientId)
                .audience(List.of(audience))
                .issuedAt(now)
                .notBefore(now)
                .expiresAt(now.plus(ttl))
                .id(UUID.randomUUID().toString())
                .claim(ServiceTokens.IDENTITY_CLAIM, batch ? ServiceTokens.BATCH : clientId);
        if (batch) {
            claims.claim(ServiceTokens.JOB_CLAIM, jobName).claim(ServiceTokens.JOB_EXECUTION_CLAIM, jobExecutionId);
        }
        JwsHeader header = JwsHeader.with(SignatureAlgorithm.RS256).type(ServiceTokens.TYPE).keyId(keyId).build();
        String token = encoder.encode(JwtEncoderParameters.from(header, claims.build())).getTokenValue();
        return new Issued(token, ttl);
    }

    private static byte[] sha256(String value) {
        try {
            return MessageDigest.getInstance("SHA-256").digest(value.getBytes(StandardCharsets.UTF_8));
        } catch (NoSuchAlgorithmException e) {
            throw new IllegalStateException(e);
        }
    }
}
