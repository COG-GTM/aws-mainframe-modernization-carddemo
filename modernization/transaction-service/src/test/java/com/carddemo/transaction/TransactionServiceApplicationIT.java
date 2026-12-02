package com.carddemo.transaction;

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

/** Boots transaction-service against PostgreSQL 16 (Testcontainers), connected as its own role, as Compose does. */
@SpringBootTest(webEnvironment = SpringBootTest.WebEnvironment.RANDOM_PORT)
class TransactionServiceApplicationIT {

    @DynamicPropertySource
    static void database(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "transaction");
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
        ServiceSchemaAssertions.assertFlywayHistoryInOwnSchema(jdbc, "transaction");
    }

    @Test
    void roleCannotUseAnotherServicesSchema() {
        ServiceSchemaAssertions.assertNoAccessToOtherSchemas(jdbc, "transaction");
    }

    @Test
    void unknownPathReturnsTheErrorEnvelope() {
        ServiceSchemaAssertions.assertNotFoundEnvelope(port);
    }
}
