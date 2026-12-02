package com.carddemo.common.security;

import com.carddemo.common.traceability.NoCobolSource;
import com.nimbusds.jose.JOSEObjectType;
import com.nimbusds.jose.proc.DefaultJOSEObjectTypeVerifier;
import com.nimbusds.jose.proc.SecurityContext;
import com.nimbusds.jwt.proc.ConfigurableJWTProcessor;
import java.security.interfaces.RSAPublicKey;
import java.time.Duration;
import java.util.List;
import java.util.function.Consumer;
import org.springframework.security.oauth2.core.DelegatingOAuth2TokenValidator;
import org.springframework.security.oauth2.core.OAuth2Error;
import org.springframework.security.oauth2.core.OAuth2TokenValidator;
import org.springframework.security.oauth2.core.OAuth2TokenValidatorResult;
import org.springframework.security.oauth2.jwt.Jwt;
import org.springframework.security.oauth2.jwt.JwtClaimNames;
import org.springframework.security.oauth2.jwt.JwtException;
import org.springframework.security.oauth2.jwt.JwtIssuerValidator;
import org.springframework.security.oauth2.jwt.JwtTimestampValidator;
import org.springframework.security.oauth2.jwt.JwtValidationException;
import org.springframework.security.oauth2.jwt.NimbusJwtDecoder;

/**
 * Verifies a service JWT for one audience (ADR-0008 / architecture §10): RS256 signature from auth-service, {@code typ}
 * {@value ServiceTokens#TYPE} (so an end-user token never passes), issuer, audience, expiry and caller identity, and
 * {@code BATCH} only for a batch-service job execution (L37).
 */
@NoCobolSource(reason = "ADR-0008 / architecture §10: service JWT verification")
public class ServiceTokenVerifier {

    private static final Duration CLOCK_SKEW = Duration.ofSeconds(5);

    private final NimbusJwtDecoder decoder;

    private ServiceTokenVerifier(NimbusJwtDecoder decoder, String audience) {
        this.decoder = decoder;
        decoder.setJwtValidator(validator(audience));
    }

    public static ServiceTokenVerifier forJwks(String jwksUri, String audience) {
        return new ServiceTokenVerifier(
                NimbusJwtDecoder.withJwkSetUri(jwksUri).jwtProcessorCustomizer(serviceType()).build(), audience);
    }

    public static ServiceTokenVerifier forPublicKey(RSAPublicKey key, String audience) {
        return new ServiceTokenVerifier(
                NimbusJwtDecoder.withPublicKey(key).jwtProcessorCustomizer(serviceType()).build(), audience);
    }

    public ServicePrincipal verify(String token) {
        Jwt jwt;
        try {
            jwt = decoder.decode(token);
        } catch (JwtValidationException e) {
            boolean expired = e.getErrors().stream().anyMatch(err -> err.getDescription() != null
                    && err.getDescription().contains("expired"));
            throw new ServiceTokenException(expired ? "Service token expired" : "Service token rejected", e);
        } catch (JwtException e) {
            throw new ServiceTokenException("Service token rejected", e);
        }
        Object jex = jwt.getClaims().get(ServiceTokens.JOB_EXECUTION_CLAIM);
        return new ServicePrincipal(jwt.getSubject(), jwt.getClaimAsString(ServiceTokens.IDENTITY_CLAIM),
                jwt.getClaimAsString(ServiceTokens.JOB_CLAIM), jex instanceof Number n ? n.longValue() : null);
    }

    private static Consumer<ConfigurableJWTProcessor<SecurityContext>> serviceType() {
        return processor -> processor.setJWSTypeVerifier(
                new DefaultJOSEObjectTypeVerifier<>(new JOSEObjectType(ServiceTokens.TYPE)));
    }

    private static OAuth2TokenValidator<Jwt> validator(String audience) {
        return new DelegatingOAuth2TokenValidator<>(List.of(
                new JwtTimestampValidator(CLOCK_SKEW),
                new JwtIssuerValidator(ServiceTokens.ISSUER),
                check("typ", jwt -> ServiceTokens.TYPE.equals(jwt.getHeaders().get("typ"))),
                check(JwtClaimNames.EXP, jwt -> jwt.getExpiresAt() != null && jwt.getIssuedAt() != null
                        && !jwt.getExpiresAt().isAfter(jwt.getIssuedAt().plus(ServiceTokens.MAX_TTL))),
                check(JwtClaimNames.AUD, jwt -> jwt.getAudience() != null && jwt.getAudience().contains(audience)),
                check(ServiceTokens.IDENTITY_CLAIM, ServiceTokenVerifier::identityAllowed)));
    }

    /** {@code BATCH} only with the batch-service client and a named job execution; otherwise the client id, no job. */
    private static boolean identityAllowed(Jwt jwt) {
        String identity = jwt.getClaimAsString(ServiceTokens.IDENTITY_CLAIM);
        String client = jwt.getSubject();
        if (identity == null || client == null || !ServiceTokens.SERVICES.contains(client)) {
            return false;
        }
        Object job = jwt.getClaims().get(ServiceTokens.JOB_CLAIM);
        Object execution = jwt.getClaims().get(ServiceTokens.JOB_EXECUTION_CLAIM);
        if (ServiceTokens.BATCH.equals(identity)) {
            return ServiceTokens.BATCH_CLIENT.equals(client) && job instanceof String name
                    && ServiceTokens.isJobName(name) && execution instanceof Number;
        }
        return identity.equals(client) && job == null && execution == null;
    }

    private static OAuth2TokenValidator<Jwt> check(String claim, java.util.function.Predicate<Jwt> test) {
        OAuth2Error error = new OAuth2Error("invalid_token", "Invalid service token claim " + claim, null);
        return jwt -> test.test(jwt) ? OAuth2TokenValidatorResult.success() : OAuth2TokenValidatorResult.failure(error);
    }
}
