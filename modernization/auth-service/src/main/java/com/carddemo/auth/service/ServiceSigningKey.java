package com.carddemo.auth.service;

import com.carddemo.common.traceability.NoCobolSource;
import com.nimbusds.jose.JOSEException;
import com.nimbusds.jose.JWSAlgorithm;
import com.nimbusds.jose.jwk.JWKSet;
import com.nimbusds.jose.jwk.KeyUse;
import com.nimbusds.jose.jwk.RSAKey;
import java.security.KeyFactory;
import java.security.KeyPairGenerator;
import java.security.interfaces.RSAPrivateCrtKey;
import java.security.interfaces.RSAPublicKey;
import java.security.spec.PKCS8EncodedKeySpec;
import java.security.spec.RSAPublicKeySpec;
import java.util.Base64;
import java.util.Map;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.core.env.Environment;
import org.springframework.core.env.Profiles;
import org.springframework.stereotype.Component;

/**
 * The RS256 key that signs service JWTs (ADR-0008 / architecture §10). Start-up fails without
 * {@code carddemo.auth.signing-key}, except in the {@code local} profile, which uses a throw-away key (L36).
 */
@Component
@NoCobolSource(reason = "ADR-0008 / architecture §10: service JWT signing key, from env or the secrets directory")
public class ServiceSigningKey {

    private static final Logger log = LoggerFactory.getLogger(ServiceSigningKey.class);

    private final RSAKey key;

    public ServiceSigningKey(AuthServiceProperties properties, Environment env) {
        RSAPrivateCrtKey privateKey;
        if (properties.signingKey() != null && !properties.signingKey().isBlank()) {
            privateKey = parse(properties.signingKey());
        } else if (env.acceptsProfiles(Profiles.of("local"))) {
            log.warn("carddemo.auth.signing-key not set: profile 'local' signs service tokens with a throw-away key");
            privateKey = generate();
        } else {
            throw new IllegalStateException("carddemo.auth.signing-key is required outside the 'local' profile");
        }
        try {
            RSAPublicKey publicKey = (RSAPublicKey) KeyFactory.getInstance("RSA")
                    .generatePublic(new RSAPublicKeySpec(privateKey.getModulus(), privateKey.getPublicExponent()));
            RSAKey withoutId = new RSAKey.Builder(publicKey).privateKey(privateKey).build();
            this.key = new RSAKey.Builder(withoutId).keyID(withoutId.computeThumbprint().toString())
                    .keyUse(KeyUse.SIGNATURE).algorithm(JWSAlgorithm.RS256).build();
        } catch (java.security.GeneralSecurityException | JOSEException e) {
            throw new IllegalStateException("carddemo.auth.signing-key is not a usable RSA key", e);
        }
    }

    public RSAKey rsaKey() {
        return key;
    }

    public RSAPublicKey publicKey() {
        try {
            return key.toRSAPublicKey();
        } catch (JOSEException e) {
            throw new IllegalStateException(e);
        }
    }

    /** The public JWK set served at {@code /.well-known/jwks.json}. */
    public Map<String, Object> publicJwkSet() {
        return new JWKSet(key.toPublicJWK()).toJSONObject();
    }

    private static RSAPrivateCrtKey parse(String pem) {
        String base64 = pem.replaceAll("-----(BEGIN|END) PRIVATE KEY-----", "").replaceAll("\\s", "");
        try {
            return (RSAPrivateCrtKey) KeyFactory.getInstance("RSA")
                    .generatePrivate(new PKCS8EncodedKeySpec(Base64.getDecoder().decode(base64)));
        } catch (Exception e) {
            throw new IllegalStateException("carddemo.auth.signing-key must be a PEM PKCS#8 RSA private key", e);
        }
    }

    private static RSAPrivateCrtKey generate() {
        try {
            KeyPairGenerator generator = KeyPairGenerator.getInstance("RSA");
            generator.initialize(2048);
            return (RSAPrivateCrtKey) generator.generateKeyPair().getPrivate();
        } catch (java.security.GeneralSecurityException e) {
            throw new IllegalStateException(e);
        }
    }
}
