package com.carddemo.common.testsupport;

import static org.assertj.core.api.Assertions.assertThat;

import java.util.Arrays;
import org.springframework.core.env.Environment;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.web.client.RestClient;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.json.JsonMapper;

/** Assertions every service's {@code *ApplicationIT} shares. */
public final class ServiceSchemaAssertions {

    private ServiceSchemaAssertions() {
    }

    public static void assertHealthUp(int port) {
        JsonNode health = get(port, "/actuator/health", 200);
        assertThat(health.path("status").asString()).isEqualTo("UP");
        // Compose probes readiness, which must fail when the datasource does.
        assertThat(get(port, "/actuator/health/readiness", 200).path("status").asString()).isEqualTo("UP");
    }

    /** Compose probes readiness; it must go DOWN with the datasource, so {@code db} has to be a member. */
    public static void assertReadinessIncludesDb(Environment environment) {
        String include = environment.getProperty("management.endpoint.health.group.readiness.include", "");
        assertThat(Arrays.stream(include.split(",")).map(String::trim)).contains("db", "readinessState");
    }

    public static void assertFlywayHistoryInOwnSchema(JdbcTemplate jdbc, String schema) {
        assertThat(jdbc.queryForObject("select current_user", String.class)).isEqualTo(CarddemoPostgres.username(schema));
        assertThat(jdbc.queryForObject("select count(*) from " + schema + ".flyway_schema_history where success",
                Integer.class)).isPositive();
        assertThat(jdbc.queryForObject("select obj_description(?::regnamespace, 'pg_namespace')", String.class, schema))
                .startsWith("CardDemo " + schema + "-service");
    }

    public static void assertNoAccessToOtherSchemas(JdbcTemplate jdbc, String schema) {
        for (String other : CarddemoPostgres.SERVICES) {
            boolean own = other.equals(schema);
            assertThat(jdbc.queryForObject("select has_schema_privilege(?, 'USAGE')", Boolean.class, other))
                    .as("USAGE on schema %s", other).isEqualTo(own);
            assertThat(jdbc.queryForObject("select has_schema_privilege(?, 'CREATE')", Boolean.class, other))
                    .as("CREATE on schema %s", other).isEqualTo(own);
        }
        assertThat(jdbc.queryForObject("select has_schema_privilege('public', 'CREATE')", Boolean.class)).isFalse();
    }

    public static void assertNotFoundEnvelope(int port) {
        JsonNode body = get(port, "/no-such-resource", 404, "text/html");
        assertThat(body.path("status").asInt()).isEqualTo(404);
        assertThat(body.path("code").asString()).isEqualTo("NOTFND");
        assertThat(body.path("traceId").asString()).hasSize(32);
        assertThat(body.has("trace")).isFalse();
    }

    private static JsonNode get(int port, String path, int expectedStatus) {
        return get(port, path, expectedStatus, "application/json");
    }

    private static JsonNode get(int port, String path, int expectedStatus, String accept) {
        return RestClient.create("http://localhost:" + port).get().uri(path).header("Accept", accept).exchange((request, response) -> {
            assertThat(response.getStatusCode().value()).as("HTTP status of %s", path).isEqualTo(expectedStatus);
            return JsonMapper.builder().build().readTree(response.getBody());
        });
    }
}
