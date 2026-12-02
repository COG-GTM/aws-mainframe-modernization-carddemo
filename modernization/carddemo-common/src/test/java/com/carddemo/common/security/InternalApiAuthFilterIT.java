package com.carddemo.common.security;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.common.security.app.InternalAuthTestApplication;
import com.carddemo.common.testsupport.InternalApiAuthContract;
import com.carddemo.common.testsupport.ServiceTokenFixture;
import java.util.List;
import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.boot.test.web.server.LocalServerPort;
import org.springframework.context.ApplicationContext;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;

/** {@code g-internal-auth}: the common filter and interceptor on a stand-in service (ADR-0008 / architecture §10). */
@Tag("g-internal-auth")
@SpringBootTest(classes = InternalAuthTestApplication.class, webEnvironment = SpringBootTest.WebEnvironment.RANDOM_PORT,
        properties = "spring.application.name=account-service")
class InternalApiAuthFilterIT {

    @DynamicPropertySource
    static void keys(DynamicPropertyRegistry registry) {
        ServiceTokenFixture.register(registry);
    }

    @LocalServerPort
    int port;

    @Autowired
    ApplicationContext context;

    @Test
    void everyInternalEndpointRejectsMissingExpiredAndWrongIdentityTokens() {
        assertThat(InternalApiAuthContract.internalEndpoints(context)).hasSize(2);
        List<String> report = InternalApiAuthContract.assertEveryInternalEndpointRequiresAServiceToken(context, port,
                "account-service");
        assertThat(report).contains("POST /internal/v1/cycles wrong-identity(batch-service) -> 403",
                "POST /internal/v1/cycles allowed(BATCH) -> 200",
                "GET /internal/v1/accounts/{id} expired -> 401");
    }

    @Test
    void pathTricksDoNotBypassTheFilter() {
        for (String path : List.of("//internal/v1/cycles", "/internal/v1;x=y/cycles", "/INTERNAL/v1/cycles",
                "/internal/v1/./cycles", "/api/../internal/v1/cycles")) {
            int status = InternalApiAuthContract.send(port, "POST", path, null).statusCode();
            assertThat(status).as(path).isIn(400, 401, 404);
        }
    }

    @Test
    void endUserTokensStillReachApiEndpoints() {
        assertThat(InternalApiAuthContract.send(port, "GET", "/api/v1/hello",
                ServiceTokenFixture.endUser("account-service")).statusCode()).isEqualTo(200);
        assertThat(InternalApiAuthContract.send(port, "GET", "/api/v1/hello", null).statusCode()).isEqualTo(200);
    }
}
