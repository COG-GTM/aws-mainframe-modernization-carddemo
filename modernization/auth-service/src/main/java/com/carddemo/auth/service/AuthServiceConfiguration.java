package com.carddemo.auth.service;

import com.carddemo.common.security.ServiceTokenVerifier;
import com.carddemo.common.traceability.NoCobolSource;
import org.springframework.boot.context.properties.EnableConfigurationProperties;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

/** auth-service verifies service tokens for its own audience with its own key, not over HTTP (ADR-0008 / architecture §10). */
@Configuration(proxyBeanMethods = false)
@EnableConfigurationProperties(AuthServiceProperties.class)
@NoCobolSource(reason = "ADR-0008 / architecture §10: auth-service wiring for service JWTs")
public class AuthServiceConfiguration {

    @Bean
    public ServiceTokenVerifier serviceTokenVerifier(ServiceSigningKey key) {
        return ServiceTokenVerifier.forPublicKey(key.publicKey(), "auth-service");
    }
}
