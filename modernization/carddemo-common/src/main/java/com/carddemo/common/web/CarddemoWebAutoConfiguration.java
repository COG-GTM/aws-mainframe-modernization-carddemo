package com.carddemo.common.web;

import com.carddemo.common.error.CarddemoExceptionHandler;
import com.carddemo.common.traceability.NoCobolSource;
import org.springframework.boot.autoconfigure.AutoConfiguration;
import org.springframework.boot.autoconfigure.condition.ConditionalOnWebApplication;
import org.springframework.context.annotation.Import;

/** Registers the shared error envelope without component-scanning outside a service's own package (L40). */
@AutoConfiguration
@ConditionalOnWebApplication(type = ConditionalOnWebApplication.Type.SERVLET)
@Import(CarddemoExceptionHandler.class)
@NoCobolSource(reason = "Spring Boot auto-configuration")
public class CarddemoWebAutoConfiguration {
}
