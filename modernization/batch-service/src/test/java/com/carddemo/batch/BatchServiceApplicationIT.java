package com.carddemo.batch;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.batch.framework.BatchJobIdentity;
import com.carddemo.common.security.ServiceCallerIdentity;
import com.carddemo.common.testsupport.CarddemoPostgres;
import com.carddemo.common.testsupport.ServiceSchemaAssertions;
import org.junit.jupiter.api.Test;
import org.springframework.batch.core.repository.JobRepository;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.boot.test.web.server.LocalServerPort;
import org.springframework.core.env.Environment;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;

/** Boots batch-service against PostgreSQL 16 (Testcontainers), connected as its own role, as Compose does. */
@SpringBootTest(webEnvironment = SpringBootTest.WebEnvironment.RANDOM_PORT)
class BatchServiceApplicationIT {

    @DynamicPropertySource
    static void database(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "batch");
    }

    @LocalServerPort
    int port;

    @Autowired
    JdbcTemplate jdbc;

    @Autowired
    Environment environment;

    @Autowired
    ServiceCallerIdentity callerIdentity;

    @Test
    void outgoingInternalCallsTakeTheirIdentityFromTheRunningJob() {
        assertThat(callerIdentity).isInstanceOf(BatchJobIdentity.class);
    }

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
        ServiceSchemaAssertions.assertFlywayHistoryInOwnSchema(jdbc, "batch");
    }

    @Test
    void roleCannotUseAnotherServicesSchema() {
        ServiceSchemaAssertions.assertNoAccessToOtherSchemas(jdbc, "batch");
    }

    @Autowired
    JobRepository jobRepository;

    @Test
    void jobRepositoryUsesTheBatchSchema() {
        assertThat(jdbc.queryForObject("select count(*) from batch.batch_job_instance where job_name = 'POSTTRAN'",
                Integer.class)).isZero();
        assertThat(jobRepository.getJobInstances("POSTTRAN", 0, 1)).isEmpty();
    }

    @Test
    void unknownPathReturnsTheErrorEnvelope() {
        ServiceSchemaAssertions.assertNotFoundEnvelope(port);
    }
}
