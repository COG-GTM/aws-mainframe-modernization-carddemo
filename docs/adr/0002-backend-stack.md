# ADR-0002: Backend stack: Java 21, Spring Boot 3.3, PostgreSQL 16

## Status
Accepted (plan step s2.1)

## Context
31 COBOL programs (17 CICS online, 12 batch, 2 subprograms) over 10 VSAM KSDS files. The target needs exact decimal
arithmetic, transactional updates, batch chunking with restart, and a documented REST API for a React client.

## Decision
- Java 21 (Temurin), Spring Boot 3.3.x: Spring Web, Spring Data JPA (Hibernate 6), Bean Validation, Spring Security
  (OAuth2 resource server), Actuator, Spring Batch 5.1.
- PostgreSQL 16; Flyway for every schema change (no `ddl-auto`).
- springdoc-openapi 2.6.x exposes `/v3/api-docs`; the spec is committed under `modernization/api/`.
- Maven multi-module build under `modernization/` (parent POM pins versions); builds run with
  `JAVA_HOME=/usr/lib/jvm/java-21-openjdk-amd64`.
- Tests: JUnit 5, Spring Boot Test, Testcontainers PostgreSQL ≥ 1.21, ArchUnit. No H2.
- Logging: JSON to stdout with `traceId`; Micrometer tracing.

## Consequences
One toolchain for online and batch. Docker is needed for tests (Testcontainers). Lombok and MapStruct are not used, so
generated code does not hide traceability annotations; Java records are used for DTOs.
