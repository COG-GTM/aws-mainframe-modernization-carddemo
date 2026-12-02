# ADR-0004: Domain services with a schema per service

## Status
Accepted (plan step s2.1; decision d-service-shape)

## Context
The previous branch split customer, account and card into separate services, which left two-commit windows (C1–C3,
L16, L17): COACTUPC rewrites account and customer in one CICS task; COBIL00C and CBTRN02C write TRANSACT and rewrite
ACCTDAT in one unit of work.

## Decision
Five Spring Boot services plus a shared library, one PostgreSQL database with one schema and login role per service:

| Service | Schema | Owns (VSAM) | Programs |
|---|---|---|---|
| auth-service | `auth` | USRSEC | COSGN00C, COMEN01C, COADM01C, COUSR00C–03C |
| account-service | `account` | CUSTDATA, ACCTDATA, CARDXREF (+ posting ledger) | COACTVWC, COACTUPC |
| card-service | `card` | CARDDATA | COCRDLIC, COCRDSLC, COCRDUPC |
| transaction-service | `transaction` | TRANSACT, TCATBALF, DISCGRP, TRANTYPE, TRANCATG (+ outbox) | COTRN00C–02C, COBIL00C |
| batch-service | `batch` | GDG catalog, work datasets, JobRepository | CORPT00C and all batch programs |

Rules:
1. A role has privileges only on its own schema; Flyway runs per service with `spring.flyway.schemas=<schema>`.
2. Cross-service reads and writes go through `/internal/v1/**` APIs, never SQL.
3. Records rewritten in one COBOL unit of work are co-located (account + customer + xref in account-service).
4. A unit of work that still spans services (balance updates from COBIL00C and CBTRN02C) uses a transactional
   outbox in transaction-service and an idempotent posting API in account-service keyed by TRAN-ID alone (one ledger
   row per TRAN-ID that records the posting type, as TRANSACT's unique key requires). A replay succeeds only if
   account, amount, date and type all match; the same TRAN-ID with any difference → 409 and no second debit (L16).
   The transaction-service side is idempotent by TRAN-ID in the same way, so a replayed batch chunk is safe.
   Bill payment also takes a per-account lock and applies only if the account `version` it read still matches
   (architecture.md §5.2), standing in for COBIL00C's `READ … UPDATE`.
   A reconciliation query (transactions that have an outbox row vs. the ledger) and a repair job cover the outbox
   window (L17). CBACT04C is different: it rewrites the
   account through an interest-cycle API keyed by (account, cycle month) and writes its transactions to the
   `SYSTRAN` dataset, which COMBTRAN inserts into TRANSACT.
5. batch-service reads and loads domain data through chunked, keyset-paged internal endpoints.

## Consequences
Clear ownership and per-service deployability; the posting path is eventually consistent for a short window,
measured by the reconciliation job. Batch throughput depends on internal API chunk size (sample data is small; size
chunks at 500).
