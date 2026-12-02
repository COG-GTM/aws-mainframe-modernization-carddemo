package com.carddemo.auth.service;

import com.carddemo.common.traceability.NoCobolSource;
import java.time.Duration;
import java.util.Map;
import org.springframework.boot.context.properties.ConfigurationProperties;

/**
 * {@code carddemo.auth.*} (ADR-0008 / architecture §10). Nothing here has a default that works: the signing key and the
 * client secrets come from env ({@code CARDDEMO_AUTH_SIGNINGKEY}, {@code CARDDEMO_AUTH_CLIENTS_BATCH_SECRET}, ...) or
 * the secrets directory (L36).
 *
 * @param signingKey PEM PKCS#8 RSA private key that signs service JWTs
 * @param clients service clients keyed by short name; {@code batch} is client id {@code batch-service}
 * @param serviceTokenTtl lifetime of a service JWT, from one second to five minutes
 */
@ConfigurationProperties("carddemo.auth")
@NoCobolSource(reason = "ADR-0008 / architecture §10: auth-service signing key and service clients")
public record AuthServiceProperties(String signingKey, Map<String, Client> clients, Duration serviceTokenTtl) {

    /** @param secret the client secret; at least 32 characters */
    @NoCobolSource(reason = "ADR-0008 / architecture §10: service client credentials")
    public record Client(String secret) {
    }
}
