# ADR-0002: Backend stack: Java 21, current supported Spring Boot line, PostgreSQL 16

## Status
Accepted (plan step s2.1)

## Context
31 COBOL programs (17 CICS online, 12 batch, 2 subprograms) over 10 VSAM KSDS files. The target needs exact decimal
arithmetic, transactional updates, batch chunking with restart, and a documented REST API for a React client.

## Decision
- Java 21 (Temurin) and the current OSS-supported Spring Boot line (decision d-spring-boot-line), pinned to an exact
  version in s2.2 (Scaffold the backend). Checked on api.spring.io on 2026-12-01, that line is 4.2.x: 4.2.0 is the
  current GA release, OSS support runs to 2027-12-31, and it needs Java 17 or later (docs.spring.io system requirements),
  so Java 21 fits. Starters: Spring Web, Spring Data JPA (Hibernate, Boot-managed), Bean Validation, Spring Security
  (OAuth2 resource server), Actuator, Spring Batch (Boot-managed). The ticket named 3.3, whose OSS support ended
  2025-06-30.
- PostgreSQL 16; Flyway for every schema change (no `ddl-auto`).
- springdoc-openapi (the release line compatible with the chosen Boot line, pinned in s2.2) exposes `/v3/api-docs`; the spec is committed under `modernization/api/`.
- Maven multi-module build under `modernization/` (parent POM pins versions); builds run with
  `JAVA_HOME=/usr/lib/jvm/java-21-openjdk-amd64`.
- Tests: JUnit Jupiter (6.x with Boot 4.2, Boot-managed), Spring Boot Test, Testcontainers PostgreSQL ≥ 1.21, ArchUnit. No H2.
- Logging: JSON to stdout with `traceId`; Micrometer tracing.

## Consequences
s2.2 re-checks spring.io and moves the pin forward if a newer line has shipped before it lands. Upgrades within the
line are patch bumps of the parent POM.
One toolchain for online and batch. Docker is needed for tests (Testcontainers). Lombok and MapStruct are not used, so
generated code does not hide traceability annotations; Java records are used for DTOs.
