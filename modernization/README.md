# CardDemo modernization (Java 21 / Spring Boot 4.2.0)

Backend scaffold for plan step s2.2. Stack and conventions: [`docs/migration/architecture.md`](../docs/migration/architecture.md)
and [`docs/adr/`](../docs/adr/README.md).

| Module | Schema / port | Owns (ADR-0004) |
|---|---|---|
| `carddemo-common` | — | `@CobolSource` traceability, error envelope (`CicsResp`), keyset paging, COBOL value helpers, copybook-driven record codec (zoned, COMP-3, COMP, REDEFINES, OCCURS; cp037 and ASCII), CSUTLDTC and COBDATFT date utilities; test-jar with the ArchUnit rules and the Testcontainers PostgreSQL helper |
| `auth-service` | `auth` / 8081 | USRSEC |
| `account-service` | `account` / 8082 | CUSTDATA, ACCTDATA, CARDXREF |
| `card-service` | `card` / 8083 | CARDDATA |
| `transaction-service` | `transaction` / 8084 | TRANSACT, TCATBALF, DISCGRP, TRANTYPE, TRANCATG |
| `batch-service` | `batch` / 8085 | GDG catalog, Spring Batch JobRepository |
| `data-loader` | all five, each as its service role / CLI | Sample-data load (IDCAMS REPRO steps) with g-load reconciliation: [`data-loader/README.md`](data-loader/README.md) |

## Build and test

```bash
cd modernization
JAVA_HOME=/usr/lib/jvm/java-21-openjdk-amd64 mvn -B verify   # plain mvn may pick Java 17
```

Unit tests and the per-module `TraceabilityTest` (ADR-0009: every class has `@CobolSource` or `@NoCobolSource`, every
name exists in `docs/migration/inventory.json`) run in `test`; `*IT` classes start PostgreSQL 16 with Testcontainers
(Docker required) and run in `integration-test`.

## Local stack

Needs Compose 2.26+ (the service secret mounts use `volume.subpath`) and Docker Engine 28+ (older engines let hosts on the same
network segment reach ports published on `127.0.0.1`).

```bash
cd modernization
docker compose up -d --build --wait     # postgres + 5 services + web (SPA on 127.0.0.1:8080), all healthy
scripts/compose-health.sh               # prints each /actuator/health
docker compose down -v                  # drops the database, generated secrets and batch datasets/GDG files
```

- No credential is committed. On first start the postgres container writes random passwords (or the values from an
  optional `.env`, see `.env.example`) into the `carddemo-secrets` volume; `postgres/init/01-carddemo-schemas.sh`
  creates one schema and login role per service, and each service mounts only its own password file and reads it with
  `spring.config.import=configtree`.
- Ports bind to `127.0.0.1`. Override any host port in `.env`, e.g. `TRANSACTION_SERVICE_PORT=18084` when 8084 is taken, or `WEB_PORT` for the `web` frontend (8080).
- Behind a restricted network set `MAVEN_MIRROR_URL` (e.g. `https://maven-central.storage-download.googleapis.com/maven2/`).
