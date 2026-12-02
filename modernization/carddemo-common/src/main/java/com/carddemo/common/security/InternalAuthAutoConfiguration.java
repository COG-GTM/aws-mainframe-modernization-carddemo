package com.carddemo.common.security;

import com.carddemo.common.traceability.NoCobolSource;
import java.security.KeyFactory;
import java.security.interfaces.RSAPublicKey;
import java.security.spec.X509EncodedKeySpec;
import java.util.Base64;
import org.springframework.beans.factory.ObjectProvider;
import io.swagger.v3.oas.models.Components;
import io.swagger.v3.oas.models.security.SecurityRequirement;
import io.swagger.v3.oas.models.security.SecurityScheme;
import org.springdoc.core.customizers.OpenApiCustomizer;
import org.springframework.boot.autoconfigure.AutoConfiguration;
import org.springframework.boot.autoconfigure.condition.ConditionalOnClass;
import org.springframework.boot.autoconfigure.condition.ConditionalOnMissingBean;
import org.springframework.boot.autoconfigure.condition.ConditionalOnWebApplication;
import org.springframework.boot.context.properties.EnableConfigurationProperties;
import org.springframework.boot.web.servlet.FilterRegistrationBean;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Condition;
import org.springframework.context.annotation.ConditionContext;
import org.springframework.context.annotation.Conditional;
import org.springframework.context.annotation.Configuration;
import org.springframework.core.Ordered;
import org.springframework.core.env.Environment;
import org.springframework.core.type.AnnotatedTypeMetadata;
import org.springframework.web.servlet.config.annotation.InterceptorRegistry;
import org.springframework.web.servlet.config.annotation.WebMvcConfigurer;
import tools.jackson.databind.json.JsonMapper;

/**
 * Service-to-service auth in every service (ADR-0008 / architecture §10): {@link InternalApiAuthFilter} on all requests,
 * {@link InternalApiAuthorizationInterceptor} on handlers and, when this service has client credentials,
 * {@link InternalApiClients} for its outgoing internal calls (also outside a web server, e.g. a batch {@code --job=} run).
 */
@AutoConfiguration
@EnableConfigurationProperties(InternalAuthProperties.class)
@NoCobolSource(reason = "ADR-0008 / architecture §10: service-to-service auth auto-configuration")
public class InternalAuthAutoConfiguration {

    static final String DEFAULT_AUTH_URL = "http://localhost:8081";

    /** The inbound side: only a servlet web server has {@code /internal/v1/**} endpoints to protect. */
    @Configuration(proxyBeanMethods = false)
    @ConditionalOnWebApplication(type = ConditionalOnWebApplication.Type.SERVLET)
    @NoCobolSource(reason = "ADR-0008 / architecture §10: /internal/v1 filter and caller checks")
    static class InboundConfiguration {

        @Bean
        @ConditionalOnMissingBean
        public ServiceTokenVerifier serviceTokenVerifier(InternalAuthProperties properties, Environment env) {
            String audience = serviceName(properties, env);
            if (properties.publicKey() != null && !properties.publicKey().isBlank()) {
                return ServiceTokenVerifier.forPublicKey(parsePublicKey(properties.publicKey()), audience);
            }
            String jwks = properties.jwksUri() != null ? properties.jwksUri()
                    : DEFAULT_AUTH_URL + "/.well-known/jwks.json";
            return ServiceTokenVerifier.forJwks(jwks, audience);
        }

        @Bean
        public FilterRegistrationBean<InternalApiAuthFilter> internalApiAuthFilter(ServiceTokenVerifier verifier,
                                                                                   ObjectProvider<JsonMapper> json) {
            FilterRegistrationBean<InternalApiAuthFilter> registration =
                    new FilterRegistrationBean<>(new InternalApiAuthFilter(verifier, mapper(json)));
            registration.addUrlPatterns("/*");
            registration.setOrder(Ordered.HIGHEST_PRECEDENCE + 10);
            return registration;
        }

        @Bean
        public WebMvcConfigurer internalApiAuthorization(ObjectProvider<JsonMapper> json) {
            InternalApiAuthorizationInterceptor interceptor = new InternalApiAuthorizationInterceptor(mapper(json));
            return new WebMvcConfigurer() {
                @Override
                public void addInterceptors(InterceptorRegistry registry) {
                    registry.addInterceptor(interceptor).order(Ordered.HIGHEST_PRECEDENCE);
                }
            };
        }
    }

    /** The published OpenAPI spec says what the filter enforces: every {@code /internal/v1} operation needs it. */
    @Configuration(proxyBeanMethods = false)
    @ConditionalOnClass(name = "org.springdoc.core.customizers.OpenApiCustomizer")
    @NoCobolSource(reason = "ADR-0008 / architecture §10: service token documented on /internal/v1")
    static class OpenApiConfiguration {

        static final String SCHEME = "serviceToken";

        @Bean
        public OpenApiCustomizer internalApiServiceToken() {
            return openApi -> {
                if (openApi.getPaths() == null) {
                    return;
                }
                boolean internal = false;
                for (var path : openApi.getPaths().entrySet()) {
                    if (ServiceTokens.isInternalPath(path.getKey())) {
                        internal = true;
                        path.getValue().readOperations()
                                .forEach(op -> op.addSecurityItem(new SecurityRequirement().addList(SCHEME)));
                    }
                }
                if (internal) {
                    if (openApi.getComponents() == null) {
                        openApi.setComponents(new Components());
                    }
                    openApi.getComponents().addSecuritySchemes(SCHEME, new SecurityScheme()
                            .type(SecurityScheme.Type.HTTP).scheme("bearer").bearerFormat(ServiceTokens.TYPE)
                            .description("Service JWT from auth-service POST /oauth2/token (client credentials)"));
                }
            };
        }
    }

    @Bean
    @ConditionalOnMissingBean
    public ServiceCallerIdentity serviceCallerIdentity() {
        return ServiceCallerIdentity.SERVICE;
    }

    @Bean
    @ConditionalOnMissingBean
    @Conditional(ClientSecretConfigured.class)
    public ServiceTokenClient serviceTokenClient(InternalAuthProperties properties, Environment env) {
        String tokenUri = properties.tokenUri() != null ? properties.tokenUri() : DEFAULT_AUTH_URL + "/oauth2/token";
        String clientId = properties.clientId() != null ? properties.clientId() : serviceName(properties, env);
        return new ServiceTokenClient(tokenUri, clientId, properties.clientSecret());
    }

    @Bean
    @ConditionalOnMissingBean
    @Conditional(ClientSecretConfigured.class)
    public InternalApiClients internalApiClients(ServiceTokenClient tokens, ServiceCallerIdentity identity) {
        return new InternalApiClients(tokens, identity);
    }

    private static String serviceName(InternalAuthProperties properties, Environment env) {
        String name = properties.serviceName() != null ? properties.serviceName()
                : env.getProperty("spring.application.name");
        if (name == null || name.isBlank()) {
            throw new IllegalStateException("carddemo.internal-auth.service-name or spring.application.name required");
        }
        return name;
    }

    private static JsonMapper mapper(ObjectProvider<JsonMapper> json) {
        return json.getIfAvailable(() -> JsonMapper.builder().build());
    }

    static RSAPublicKey parsePublicKey(String pem) {
        String base64 = pem.replaceAll("-----(BEGIN|END) PUBLIC KEY-----", "").replaceAll("\\s", "");
        try {
            return (RSAPublicKey) KeyFactory.getInstance("RSA")
                    .generatePublic(new X509EncodedKeySpec(Base64.getDecoder().decode(base64)));
        } catch (Exception e) {
            throw new IllegalStateException("carddemo.internal-auth.public-key is not a PEM RSA public key", e);
        }
    }

    /** An empty client secret counts as unset: jobs that never call /internal/v1 still start. */
    @NoCobolSource(reason = "ADR-0008 / architecture §10: outgoing service tokens only with a client secret")
    static class ClientSecretConfigured implements Condition {
        @Override
        public boolean matches(ConditionContext context, AnnotatedTypeMetadata metadata) {
            String secret = context.getEnvironment().getProperty("carddemo.internal-auth.client-secret");
            return secret != null && !secret.isBlank();
        }
    }
}
