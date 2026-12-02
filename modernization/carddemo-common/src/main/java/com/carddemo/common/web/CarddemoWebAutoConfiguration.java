package com.carddemo.common.web;

import com.carddemo.common.error.CarddemoExceptionHandler;
import com.carddemo.common.traceability.NoCobolSource;
import org.springframework.boot.autoconfigure.AutoConfiguration;
import org.springframework.boot.autoconfigure.condition.ConditionalOnWebApplication;
import org.springframework.boot.autoconfigure.condition.ConditionalOnExpression;
import org.springframework.boot.context.properties.EnableConfigurationProperties;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Import;

/** Registers the shared error envelope without component-scanning outside a service's own package (L40). */
@AutoConfiguration
@ConditionalOnWebApplication(type = ConditionalOnWebApplication.Type.SERVLET)
@Import(CarddemoExceptionHandler.class)
@NoCobolSource(reason = "Spring Boot auto-configuration")
@EnableConfigurationProperties(BatchWindowProperties.class)
public class CarddemoWebAutoConfiguration {

    /** The CLOSEFIL/OPENFIL batch window, when {@code carddemo.batch-window.url} names batch-service. */
    @Bean
    @ConditionalOnExpression("'${carddemo.batch-window.url:}' != ''")
    BatchWindowFilter batchWindowFilter(BatchWindowProperties properties,
            org.springframework.beans.factory.ObjectProvider<com.carddemo.common.security.InternalApiClients> internal) {
        return new BatchWindowFilter(properties,
                BatchWindowFilter.fromBatchService(properties.url(), internal.getIfAvailable()),
                java.time.Clock.systemUTC());
    }
}
