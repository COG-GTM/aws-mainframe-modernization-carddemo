package com.carddemo.common.security;

import com.carddemo.common.traceability.NoCobolSource;
import org.springframework.boot.context.properties.ConfigurationProperties;

/**
 * {@code carddemo.internal-auth.*} (ADR-0008 / architecture §10). The client secret comes from env
 * ({@code CARDDEMO_INTERNALAUTH_CLIENTSECRET}) or the secrets directory; there is no default.
 *
 * @param serviceName audience this service accepts; defaults to {@code spring.application.name}
 * @param jwksUri auth-service JWKS used to verify service tokens
 * @param publicKey optional PEM RSA public key used instead of {@code jwksUri}
 * @param tokenUri auth-service client-credentials endpoint
 * @param clientId this service's client id; defaults to {@code serviceName}
 * @param clientSecret this service's client secret
 */
@ConfigurationProperties("carddemo.internal-auth")
@NoCobolSource(reason = "ADR-0008 / architecture §10: service-to-service auth settings")
public record InternalAuthProperties(String serviceName, String jwksUri, String publicKey, String tokenUri,
                                     String clientId, String clientSecret) {
}
