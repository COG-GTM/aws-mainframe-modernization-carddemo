# Architecture decision records

Format: [MADR](https://adr.github.io/madr/)-style, one decision per file, `NNNN-kebab-title.md`, with the sections
`Status`, `Context`, `Decision`, `Consequences`. Accepted ADRs are not edited: a change is a new ADR whose status says
`Supersedes ADR-NNNN`, and the old one is marked `Superseded by ADR-MMMM`. The overview is
[`docs/migration/architecture.md`](../migration/architecture.md). `scripts/architecture/check_architecture.py` fails CI
if an ADR is missing from this index or lacks a required section.

| ADR | Title | Status |
|---|---|---|
| [0001](0001-record-architecture-decisions.md) | Record architecture decisions | Accepted |
| [0002](0002-backend-stack.md) | Backend stack: Java 21, current supported Spring Boot line, PostgreSQL 16 | Accepted |
| [0003](0003-frontend-stack.md) | Frontend stack: React 18, TypeScript, Vite, generated API client | Accepted |
| [0004](0004-domain-services-with-schema-per-service.md) | Domain services with a schema per service | Accepted |
| [0005](0005-cics-to-rest-mapping.md) | CICS pseudo-conversations become stateless REST and React routes | Accepted |
| [0006](0006-optimistic-locking-for-read-update-rewrite.md) | READ UPDATE / REWRITE becomes optimistic locking | Accepted |
| [0007](0007-error-envelope-resp-codes-and-abends.md) | One error envelope for RESP codes and abends | Accepted |
| [0008](0008-security-bcrypt-jwt-and-server-side-roles.md) | BCrypt passwords, JWT sign-on, server-side roles | Accepted |
| [0009](0009-traceability-to-cobol-program-and-paragraph.md) | Traceability to COBOL program and paragraph | Accepted |
| [0010](0010-batch-spring-batch-flow-and-triggers.md) | Batch as Spring Batch jobs in one flow with cron and CLI triggers | Accepted |
| [0011](0011-runtime-docker-compose-and-github-actions.md) | Runtime: Docker Compose locally, GitHub Actions CI | Accepted |
| [0012](0012-data-types-and-persistence-conventions.md) | Data types and persistence conventions | Accepted |
| [0013](0013-verification-golden-set-and-flow-tests.md) | Verification: golden-set batch diff and UI flow tests | Accepted |
