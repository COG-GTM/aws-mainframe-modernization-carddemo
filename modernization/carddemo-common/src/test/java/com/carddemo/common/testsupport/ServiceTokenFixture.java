package com.carddemo.common.testsupport;

import com.carddemo.common.security.ServiceTokens;
import com.nimbusds.jose.JOSEException;
import com.nimbusds.jose.JOSEObjectType;
import com.nimbusds.jose.JWSAlgorithm;
import com.nimbusds.jose.JWSHeader;
import com.nimbusds.jose.crypto.RSASSASigner;
import com.nimbusds.jwt.JWTClaimsSet;
import com.nimbusds.jwt.SignedJWT;
import java.security.KeyPair;
import java.security.KeyPairGenerator;
import java.security.NoSuchAlgorithmException;
import java.time.Duration;
import java.time.Instant;
import java.util.Base64;
import java.util.Date;
import java.util.UUID;
import org.springframework.test.context.DynamicPropertyRegistry;

/**
 * Per-JVM generated RS256 key pair standing in for auth-service's signing key in tests, and service/end-user tokens
 * signed with it (ADR-0008 / architecture §10). Nothing here is a committed secret.
 */
public final class ServiceTokenFixture {

    /** Job name on fixture {@code BATCH} tokens. */
    public static final String JOB = "TESTJOB";

    private static final KeyPair KEYS = generate();
    private static final KeyPair FOREIGN = generate();
    private static final String CLIENT_SECRET = generatedSecret();

    private ServiceTokenFixture() {
    }

    /** auth-service signs with the generated key; every other service verifies with its public half. */
    public static void register(DynamicPropertyRegistry registry) {
        registry.add("carddemo.auth.signing-key", ServiceTokenFixture::signingKeyPem);
        registry.add("carddemo.internal-auth.public-key", ServiceTokenFixture::publicKeyPem);
        registry.add("carddemo.internal-auth.client-secret", ServiceTokenFixture::clientSecret);
    }

    /** A client secret generated for this test run (never committed). */
    public static String clientSecret() {
        return CLIENT_SECRET;
    }

    public static String signingKeyPem() {
        return pem("PRIVATE KEY", KEYS.getPrivate().getEncoded());
    }

    public static String publicKeyPem() {
        return pem("PUBLIC KEY", KEYS.getPublic().getEncoded());
    }

    public static KeyPair keys() {
        return KEYS;
    }

    /** A valid token for {@code audience} with caller identity {@code caller} ({@code BATCH} or a client id). */
    public static String valid(String audience, String caller) {
        return forCaller(KEYS, audience, caller, Instant.now(), ServiceTokens.MAX_TTL);
    }

    public static String expired(String audience, String caller) {
        return forCaller(KEYS, audience, caller, Instant.now().minus(Duration.ofMinutes(10)), ServiceTokens.MAX_TTL);
    }

    /** Correct claims, signed by a key auth-service never published. */
    public static String foreignKey(String audience, String caller) {
        return forCaller(FOREIGN, audience, caller, Instant.now(), ServiceTokens.MAX_TTL);
    }

    /** {@code BATCH} from batch-service with a job execution id but no job name. */
    public static String unnamedBatchJob(String audience) {
        return sign(KEYS, ServiceTokens.TYPE, claims(audience, ServiceTokens.BATCH_CLIENT, Instant.now(), ServiceTokens.MAX_TTL)
                .claim(ServiceTokens.IDENTITY_CLAIM, ServiceTokens.BATCH)
                .claim(ServiceTokens.JOB_EXECUTION_CLAIM, 1L).build());
    }

    /** {@code BATCH} claimed by a client other than batch-service (L37). */
    public static String forgedBatch(String audience) {
        return sign(KEYS, ServiceTokens.TYPE, claims(audience, "account-service", Instant.now(), ServiceTokens.MAX_TTL)
                .claim(ServiceTokens.IDENTITY_CLAIM, ServiceTokens.BATCH)
                .claim(ServiceTokens.JOB_CLAIM, JOB).claim(ServiceTokens.JOB_EXECUTION_CLAIM, 1L).build());
    }

    /** An end-user sign-on token shape (ADR-0008: {@code sub}, {@code typ} A/U, {@code tv}), same signing key. */
    public static String endUser(String audience) {
        return sign(KEYS, "JWT", claims(audience, "USER0001", Instant.now(), Duration.ofMinutes(30))
                .claim("typ", "U").claim("tv", 0).build());
    }

    public static String token(KeyPair keys, String type, JWTClaimsSet claims) {
        return sign(keys, type, claims);
    }

    private static String forCaller(KeyPair keys, String audience, String caller, Instant issuedAt, Duration ttl) {
        boolean batch = ServiceTokens.BATCH.equals(caller);
        JWTClaimsSet.Builder claims = claims(audience, batch ? ServiceTokens.BATCH_CLIENT : caller, issuedAt, ttl)
                .claim(ServiceTokens.IDENTITY_CLAIM, caller);
        if (batch) {
            claims.claim(ServiceTokens.JOB_CLAIM, JOB).claim(ServiceTokens.JOB_EXECUTION_CLAIM, 1L);
        }
        return sign(keys, ServiceTokens.TYPE, claims.build());
    }

    private static JWTClaimsSet.Builder claims(String audience, String subject, Instant issuedAt, Duration ttl) {
        return new JWTClaimsSet.Builder()
                .issuer(ServiceTokens.ISSUER)
                .subject(subject)
                .audience(audience)
                .issueTime(Date.from(issuedAt))
                .notBeforeTime(Date.from(issuedAt))
                .expirationTime(Date.from(issuedAt.plus(ttl)))
                .jwtID(UUID.randomUUID().toString());
    }

    private static String sign(KeyPair keys, String type, JWTClaimsSet claims) {
        try {
            SignedJWT jwt = new SignedJWT(new JWSHeader.Builder(JWSAlgorithm.RS256).type(new JOSEObjectType(type))
                    .build(), claims);
            jwt.sign(new RSASSASigner(keys.getPrivate()));
            return jwt.serialize();
        } catch (JOSEException e) {
            throw new IllegalStateException(e);
        }
    }

    private static String pem(String type, byte[] der) {
        return "-----BEGIN " + type + "-----\n" + Base64.getMimeEncoder(64, "\n".getBytes()).encodeToString(der)
                + "\n-----END " + type + "-----\n";
    }

    private static String generatedSecret() {
        byte[] bytes = new byte[24];
        new java.security.SecureRandom().nextBytes(bytes);
        return java.util.HexFormat.of().formatHex(bytes);
    }

    private static KeyPair generate() {
        try {
            KeyPairGenerator generator = KeyPairGenerator.getInstance("RSA");
            generator.initialize(2048);
            return generator.generateKeyPair();
        } catch (NoSuchAlgorithmException e) {
            throw new IllegalStateException(e);
        }
    }
}
