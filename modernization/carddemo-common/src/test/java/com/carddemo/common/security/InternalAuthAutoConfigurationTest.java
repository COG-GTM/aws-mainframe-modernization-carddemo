package com.carddemo.common.security;

import static org.assertj.core.api.Assertions.assertThat;

import java.security.SecureRandom;
import java.util.HexFormat;
import org.junit.jupiter.api.Test;
import org.springframework.boot.autoconfigure.AutoConfigurations;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;

/** Outgoing service tokens are configured only with a non-blank client secret (ADR-0008 / architecture §10). */
class InternalAuthAutoConfigurationTest {

    private final ApplicationContextRunner runner = new ApplicationContextRunner()
            .withConfiguration(AutoConfigurations.of(InternalAuthAutoConfiguration.class))
            .withPropertyValues("spring.application.name=batch-service");

    @Test
    void aBlankClientSecretLeavesTheTokenClientOutInsteadOfFailingStartup() {
        runner.withPropertyValues("carddemo.internal-auth.client-secret=  ").run(context -> {
            assertThat(context).hasNotFailed();
            assertThat(context).doesNotHaveBean(ServiceTokenClient.class);
            assertThat(context).doesNotHaveBean(InternalApiClients.class);
        });
    }

    @Test
    void aClientSecretConfiguresTheTokenClient() {
        String secret = HexFormat.of().formatHex(new SecureRandom().generateSeed(16));
        runner.withPropertyValues("carddemo.internal-auth.client-secret=" + secret).run(context -> {
            assertThat(context).hasSingleBean(ServiceTokenClient.class);
            assertThat(context).hasSingleBean(InternalApiClients.class);
        });
    }
}
