package com.carddemo.common.testsupport;

import java.security.SecureRandom;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.testcontainers.images.builder.Transferable;
import org.testcontainers.postgresql.PostgreSQLContainer;
import org.testcontainers.utility.DockerImageName;
import org.testcontainers.utility.MountableFile;

/**
 * One PostgreSQL 16 container per test JVM, initialised by the same {@code postgres/init/01-carddemo-schemas.sh} as
 * Compose (schemas and roles per ADR-0004), with random per-run role passwords. Never H2 (ADR-0013).
 */
public final class CarddemoPostgres {

    public static final List<String> SERVICES = List.of("auth", "account", "card", "transaction", "batch");
    public static final String DATABASE = "carddemo";

    private static final Map<String, String> PASSWORDS = new LinkedHashMap<>();
    private static PostgreSQLContainer container;

    private CarddemoPostgres() {
    }

    public static synchronized PostgreSQLContainer container() {
        if (container == null) {
            SecureRandom random = new SecureRandom();
            PostgreSQLContainer c = new PostgreSQLContainer(DockerImageName.parse("postgres:16"))
                    .withDatabaseName(DATABASE)
                    .withPassword(randomPassword(random))
                    .withCopyFileToContainer(
                            MountableFile.forHostPath(CarddemoPaths.find("modernization/postgres/init/01-carddemo-schemas.sh"), 0755),
                            "/docker-entrypoint-initdb.d/01-carddemo-schemas.sh");
            for (String service : SERVICES) {
                String password = randomPassword(random);
                PASSWORDS.put(service, password);
                c.withCopyToContainer(Transferable.of(password, 0444),
                        "/run/secrets/carddemo/" + service + "/spring.datasource.password");
            }
            c.start();
            container = c;
        }
        return container;
    }

    private static String randomPassword(SecureRandom random) {
        byte[] bytes = new byte[24];
        random.nextBytes(bytes);
        return HexFormat.of().formatHex(bytes);
    }

    public static String username(String service) {
        return "carddemo_" + service;
    }

    public static String password(String service) {
        container();
        return PASSWORDS.get(service);
    }

    /**
     * Points a service's datasource at the container, logged in as the service's own role, and gives it the per-JVM
     * service-token keys ({@link ServiceTokenFixture}).
     */
    public static void register(DynamicPropertyRegistry registry, String service) {
        ServiceTokenFixture.register(registry);
        registry.add("spring.datasource.url", () -> container().getJdbcUrl());
        registry.add("spring.datasource.username", () -> username(service));
        registry.add("spring.datasource.password", () -> password(service));
    }
}
