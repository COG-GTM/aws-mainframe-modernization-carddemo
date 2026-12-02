package com.carddemo.transaction;

import com.carddemo.common.testsupport.CarddemoPostgres;
import com.carddemo.common.testsupport.InternalApiAuthContract;
import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.boot.test.web.server.LocalServerPort;
import org.springframework.context.ApplicationContext;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;

/**
 * {@code g-internal-auth} (ADR-0008 / architecture §10): every {@code /internal/v1/**} endpoint of transaction-service rejects
 * missing, invalid, expired, wrong-audience and wrong-identity service tokens.
 */
@Tag("g-internal-auth")
@SpringBootTest(webEnvironment = SpringBootTest.WebEnvironment.RANDOM_PORT)
class InternalApiAuthIT {

    @DynamicPropertySource
    static void database(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "transaction");
    }

    @LocalServerPort
    int port;

    @Autowired
    ApplicationContext context;

    @Test
    void everyInternalEndpointRequiresAServiceToken() {
        InternalApiAuthContract.assertEveryInternalEndpointRequiresAServiceToken(context, port, "transaction-service");
    }
}
