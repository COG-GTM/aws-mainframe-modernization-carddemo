package com.carddemo.card;

import com.carddemo.common.testsupport.CarddemoPostgres;
import com.carddemo.common.testsupport.ServiceSchemaAssertions;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.boot.test.web.server.LocalServerPort;
import org.springframework.core.env.Environment;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;

/** Boots card-service against PostgreSQL 16 (Testcontainers), connected as its own role, as Compose does. */
@SpringBootTest(webEnvironment = SpringBootTest.WebEnvironment.RANDOM_PORT)
class CardServiceApplicationIT {

    @DynamicPropertySource
    static void database(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "card");
    }

    @LocalServerPort
    int port;

    @Autowired
    JdbcTemplate jdbc;

    @Autowired
    Environment environment;

    @Test
    void healthIsUp() {
        ServiceSchemaAssertions.assertHealthUp(port);
    }

    @Test
    void readinessFollowsTheDatabase() {
        ServiceSchemaAssertions.assertReadinessIncludesDb(environment);
    }

    @Test
    void flywayMigratesOnlyTheOwnSchema() {
        ServiceSchemaAssertions.assertFlywayHistoryInOwnSchema(jdbc, "card");
    }

    @Test
    void roleCannotUseAnotherServicesSchema() {
        ServiceSchemaAssertions.assertNoAccessToOtherSchemas(jdbc, "card");
    }

    @Test
    void unknownPathReturnsTheErrorEnvelope() {
        ServiceSchemaAssertions.assertNotFoundEnvelope(port);
    }
}
