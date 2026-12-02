# CardDemo target architecture (Java 21 / Spring Boot 4.2 / React 18)

Plan step **s2.1** (phase *Set up target architecture*). This file and the ADRs in [`docs/adr/`](../adr/README.md)
fix the stack and conventions every later ticket on `migrations/carddemo-java-2` follows. A change to anything
here needs a new or superseding ADR in the same PR.

No customer reference architecture was provided, so this is the recommended default. If the customer has one,
their Cognition contact replaces it here and the affected ADRs are superseded.

Inputs: [`inventory.md`](inventory.md) / `inventory.json` (s1.1) for the estate and
[`prior-work-lessons.md`](prior-work-lessons.md) (s1.2, rules `L1`–`L41`) for the traps. Rules from the lessons
are referenced by id and not repeated here.

`scripts/architecture/check_architecture.py` (run in CI by `.github/workflows/architecture.yml`) checks this
file against the inventory: every program, BMS mapset, CICS transaction, VSAM cluster and JCL member is
allocated exactly once, and every `PROGRAM` `PARAGRAPH` reference names a paragraph that exists.

## 1. Decisions in force

| Id | Decision | Where |
|---|---|---|
| d-baseline | Start fresh from `main` | [prior-work-lessons.md](prior-work-lessons.md) |
| d-scope | Core app only (31 programs, 17 screens, VSAM batch) | §5–§8 |
| d-validation | Golden-set batch diff plus automated UI flow tests | [ADR-0013](../adr/0013-verification-golden-set-and-flow-tests.md) |
| d-ui-style | Same screens and flow with a modern web look | [ADR-0003](../adr/0003-frontend-stack.md) |
| d-scheduler | In-app Spring Batch flow with cron and CLI triggers | [ADR-0010](../adr/0010-batch-spring-batch-flow-and-triggers.md) |
| d-deploy | Local Docker Compose stack and CI | [ADR-0011](../adr/0011-runtime-docker-compose-and-github-actions.md) |
| d-service-shape | Domain services with a schema per service | [ADR-0004](../adr/0004-domain-services-with-schema-per-service.md) |

## 2. Stack

| Layer | Choice | Version pin | ADR |
|---|---|---|---|
| Language / runtime | Java (Eclipse Temurin) | 21 LTS | [0002](../adr/0002-backend-stack.md) |
| Framework | Spring Boot (Web, Data JPA, Validation, Security, Actuator, Batch) | **4.2.0** (pinned in s2.2 as the `spring-boot-starter-parent` of `modernization/pom.xml`; the current OSS-supported line on api.spring.io on 2026-12-01, OSS support to 2027-12-31; needs Java 17+, so Java 21 fits) | [0002](../adr/0002-backend-stack.md) |
| Batch | Spring Batch (via Boot) | Boot-managed | [0010](../adr/0010-batch-spring-batch-flow-and-triggers.md) |
| Database | PostgreSQL | 16 | [0004](../adr/0004-domain-services-with-schema-per-service.md), [0012](../adr/0012-data-types-and-persistence-conventions.md) |
| Migrations | Flyway (one history table per schema) | Boot-managed | [0012](../adr/0012-data-types-and-persistence-conventions.md) |
| API docs | springdoc-openapi (`/v3/api-docs`), committed spec per service | **3.2.1** (`springdoc-openapi-starter-webmvc-api`, the line built against Boot 4.2.0) | [0003](../adr/0003-frontend-stack.md) |
| Build | Maven multi-module, `JAVA_HOME=/usr/lib/jvm/java-21-openjdk-amd64` | 3.9.x | [0002](../adr/0002-backend-stack.md) |
| Backend tests | JUnit Jupiter (6.x, Boot-managed), Spring Boot Test, Testcontainers PostgreSQL (never H2), ArchUnit | Testcontainers 2.0.5 (Boot-managed), ArchUnit 1.5.1 | [0013](../adr/0013-verification-golden-set-and-flow-tests.md) |
| Frontend | React + TypeScript + Vite, React Router | React 18.3, TS 5.x, Vite 5.x, Router 6.x | [0003](../adr/0003-frontend-stack.md) |
| API client | Generated from the OpenAPI specs (`openapi-typescript` + `openapi-fetch`) | — | [0003](../adr/0003-frontend-stack.md) |
| Flow tests | Playwright (against the Compose stack) | 1.4x | [0013](../adr/0013-verification-golden-set-and-flow-tests.md) |
| Runtime | Docker Compose locally; GitHub Actions CI | Compose ≥ 2.26 (`volume.subpath` secret mounts) and Docker Engine ≥ 28 (older engines let hosts on the same network segment reach `127.0.0.1`-published ports) | [0011](../adr/0011-runtime-docker-compose-and-github-actions.md) |

## 3. System view

```mermaid
flowchart LR
  B[Browser<br/>React SPA] -->|/api/v1/**<br/>Bearer JWT| W[web<br/>nginx: SPA + path proxy]
  W --> AUTH[auth-service<br/>schema auth]
  W --> ACCT[account-service<br/>schema account]
  W --> CARD[card-service<br/>schema card]
  W --> TRAN[transaction-service<br/>schema transaction]
  W --> BAT[batch-service<br/>schema batch]
  TRAN -->|/internal/v1 postings<br/>xref lookups| ACCT
  CARD -->|/internal/v1 account check| ACCT
  BAT -->|/internal/v1 bulk read/load| ACCT
  BAT --> CARD
  BAT --> TRAN
  BAT -->|role re-check| AUTH
  AUTH & ACCT & CARD & TRAN & BAT --> PG[(PostgreSQL 16<br/>one DB, 5 schemas)]
  BAT --> V[(datasets volume<br/>GDG generations)]
```

- One PostgreSQL 16 database `carddemo`, one schema and one login role per service; a role can only touch its
  own schema (ADR-0004). No service reads another service's tables.
- `/api/v1/**` is the public API (end-user JWT). `/internal/v1/**` is service-to-service only: not proxied by
  `web`, and it needs a service token (ADR-0008).
- Ports (bound to `127.0.0.1`, L39): `web` 8080, `auth-service` 8081, `account-service` 8082, `card-service` 8083,
  `transaction-service` 8084 (override with `TRANSACTION_SERVICE_PORT`; 8084 is often taken on dev VMs),
  `batch-service` 8085, `postgres` 5432.

## 4. Repository layout

```
modernization/
  pom.xml                     # parent: Java 21, Spring Boot BOM (s2.2 pin), Testcontainers, ArchUnit, springdoc
  carddemo-common/            # shared library: @CobolSource, error envelope, CICS RESP mapping, money/id/date
                              # types, CSUTLDTC date validation, JWT verification, fixed-width record codec
  auth-service/               # com.carddemo.auth
  account-service/            # com.carddemo.account
  card-service/               # com.carddemo.card
  transaction-service/        # com.carddemo.transaction
  batch-service/              # com.carddemo.batch  (Spring Batch jobs, flow, scheduler, CLI)
  frontend/                   # React 18 + TS + Vite, src/screens/<MAPSET>/..., src/api/<service>/ (generated)
  api/                        # committed OpenAPI specs, one per service (<service>.json)
  verification/               # golden-set harness (GnuCOBOL reference), Playwright flow tests
  docker-compose.yml
  .env.example                # names only, no working secrets (L36)
```

Each service: `api` (controllers, DTOs) → `service` (business logic per COBOL program) → `domain` (JPA entities,
repositories) → `client` (calls to other services' `/internal/v1`). Packages never scan outside their own root (L40).

## 5. Services and data ownership (d-service-shape)

Allocation rule (L16, L17): the records one COBOL unit of work rewrites together stay in one service where possible.
COACTUPC rewrites account **and** customer in one task, so customer, account and the card cross-reference share
`account-service`. Where a unit of work still spans two services it goes through §5.2: COBIL00C and CBTRN02C use
the posting outbox; CBACT04C uses the interest-cycle API and writes its interest transactions to `SYSTRAN`, which
COMBTRAN loads into TRANSACT.

### 5.1 VSAM cluster → table → owner

| Cluster | Record copybook | Owner service | Table | Notes |
|---|---|---|---|---|
| AWS.M2.CARDDEMO.USRSEC.VSAM.KSDS | CSUSR01Y | auth-service | `auth.users` | `SEC-USR-PWD` replaced by `password_hash` (BCrypt); `@Version` |
| AWS.M2.CARDDEMO.CUSTDATA.VSAM.KSDS | CVCUS01Y | account-service | `account.customers` | `@Version` |
| AWS.M2.CARDDEMO.ACCTDATA.VSAM.KSDS | CVACT01Y | account-service | `account.accounts` | `@Version`; balances `NUMERIC(12,2)` (L2) |
| AWS.M2.CARDDEMO.CARDXREF.VSAM.KSDS | CVACT03Y | account-service | `account.card_xref` | AIX CXACAIX → non-unique index `(acct_id, insert_seq)` (L13) |
| AWS.M2.CARDDEMO.CARDDATA.VSAM.KSDS | CVACT02Y | card-service | `card.cards` | AIX CARDAIX → non-unique index `(acct_id, insert_seq)`; `@Version` |
| AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS | CVTRA05Y | transaction-service | `transaction.transactions` | AIX on the verbatim `TRAN-PROC-TS` text; ids from a sequence (L14); `TRAN-ORIG-TS`/`TRAN-PROC-TS` kept verbatim (L7, ADR-0012) |
| AWS.M2.CARDDEMO.TCATBALF.VSAM.KSDS | CVTRA01Y | transaction-service | `transaction.tran_cat_balances` | written by POSTTRAN |
| AWS.M2.CARDDEMO.DISCGRP.VSAM.KSDS | CVTRA02Y | transaction-service | `transaction.disclosure_groups` | interest rates for INTCALC |
| AWS.M2.CARDDEMO.TRANTYPE.VSAM.KSDS | CVTRA03Y | transaction-service | `transaction.tran_types` | reference data |
| AWS.M2.CARDDEMO.TRANCATG.VSAM.KSDS | CVTRA04Y | transaction-service | `transaction.tran_categories` | reference data |
| AWS.M2.CARDDEMO.TRXFL.VSAM.KSDS | COSTM01 | batch-service | `batch` work dataset | CREASTMT sort work file, rebuilt per run |
| AWS.M2.CARDDEMO.EXPORT.DATA | CVEXPORT | batch-service | `batch` dataset | CBEXPORT/CBIMPORT file, kept as bytes (L5, L6) |
| AWS.CUSTDATA.CLUSTER | CVCUS01Y | none | — | DEFCUST sample definition; no program opens it. Not migrated |
| AWS.M2.CARDDEMO.USRSEC.VSAM.ESDS | CSUSR01Y | none | — | ESDSRRDS demo copy of USRSEC; no program opens it. Not migrated |
| AWS.M2.CARDDEMO.USRSEC.VSAM.RRDS | CSUSR01Y | none | — | ESDSRRDS demo copy of USRSEC; no program opens it. Not migrated |

Extra tables (not VSAM): `account.account_postings` (posting ledger, unique `tran_id`, L16),
`transaction.posting_outbox`, `batch.*` (Spring Batch `JobRepository`, `dataset_generation` catalog for GDGs,
`batch_window`, `report_request`).

### 5.2 Cross-service units of work

| COBOL unit of work | Records | Target |
|---|---|---|
| COBIL00C `WRITE-TRANSACT-FILE` then `UPDATE-ACCTDAT-FILE` (C1) | TRANSACT + ACCTDAT | Stands in for COBIL00C `READ-ACCTDAT-FILE` holding the record with `UPDATE`: transaction-service takes a per-account lock (PostgreSQL advisory lock) for the whole request, so a second confirmation waits and then sees the paid-off balance. It reads the account (balance + `version`), writes the transaction **and** an outbox row carrying that `version` in one local transaction, then calls account-service `POST /internal/v1/postings` (account id in the body) (idempotent by TRAN-ID, L16: a replay succeeds only if account, amount, date and posting type all match; any difference is 409). The posting applies only if the account `version` still matches (a COACTUPC edit in between gives 409 `CHANGED`; transaction-service then deletes its transaction and outbox row and returns the COBOL change message). A relay retries pending outbox rows with the same TRAN-ID and `version`; a replay of an applied posting returns the stored result. When the relay gets 409 `CHANGED` (the request died after commit and the account changed since), it applies the same compensation (delete the transaction and outbox row) and logs it, so no transaction stays recorded without its debit. Reconciliation compares only the transactions that carry an outbox row (bill payments, POSTTRAN postings) with the ledger, both ways (L17); COTRN02C entries and COMBTRAN-loaded interest rows have no posting and are not compared. |
| CBTRN02C `2700-UPDATE-TCATBAL`, `2800-UPDATE-ACCOUNT-REC`, `2900-WRITE-TRANSACTION-FILE` (C2) | TCATBALF + ACCTDAT + TRANSACT | Same posting path: TCATBAL + TRANSACT + outbox locally, account delta through the idempotent posting API. The transaction-service posting endpoint is idempotent by TRAN-ID too: a replay with identical content returns the stored result without a second TCATBAL update, any difference is 409, so a POSTTRAN chunk replayed after a lost checkpoint does not abend on the unique key. Before CBTRN02C `1500-VALIDATE-TRAN` the processor asks whether the TRAN-ID is already posted. If it is, with identical content, the stored outcome is replayed without re-validating (the balance already includes it); if the content differs, the step fails as CBTRN02C `2900-WRITE-TRANSACTION-FILE` abends on a duplicate key (L14, L21). DALYREJS is written with a restart-aware writer that truncates to the last committed chunk. |
| CBACT04C `1050-UPDATE-ACCOUNT`, `1300-B-WRITE-TX` | ACCTDAT + SYSTRAN | Account: account-service `POST /internal/v1/interest-cycles` (account id in the body) keyed by (account, cycle month = PARM-DATE `yyyyMM`): a replay with the same PARM-DATE returns the stored result, another PARM-DATE in the same month is 409, so a month is charged once (L15, L22). Interest transactions: written to the `SYSTRAN(+1)` generation by batch-service, not posted; COMBTRAN inserts them into TRANSACT. No outbox. INTCALC is the one job that does not resume mid-step: its first step unloads TCATBALF in key order to a work dataset owned by the job instance; on restart the interest step re-reads that same snapshot from the start (reader state not saved) and rebuilds the generation, so rows POSTTRAN adds later cannot shift the row-counter TRAN-IDs of CBACT04C `1300-B-WRITE-TX`. The run timestamp is resolved once per job instance and kept in its parameters, and already-applied cycles return their stored interest amounts, so TRAN-IDs (L15), amounts and both timestamps come out identical without charging twice. The generation is cataloged only when the step completes. |
| COACTUPC `9600-WRITE-PROCESSING` (C3) | ACCTDAT + CUSTDAT | One local transaction in account-service (co-located). |

## 6. Program allocation

| Program | Kind | Service | Implemented as |
|---|---|---|---|
| COSGN00C | online | auth-service | `POST /api/v1/auth/signon` + screen COSGN00 |
| COMEN01C | online | auth-service | `GET /api/v1/menus/main` (COMEN02Y options, filtered by role) + screen COMEN01 |
| COADM01C | online | auth-service | `GET /api/v1/menus/admin` (COADM02Y options; extension entries returned disabled) + screen COADM01 |
| COUSR00C | online | auth-service | `GET /api/v1/users` (keyset page) + screen COUSR00 |
| COUSR01C | online | auth-service | `POST /api/v1/users` + screen COUSR01 |
| COUSR02C | online | auth-service | `GET/PUT /api/v1/users/{userId}` + screen COUSR02 |
| COUSR03C | online | auth-service | `GET/DELETE /api/v1/users/{userId}` + screen COUSR03 |
| COACTVWC | online | account-service | `POST /api/v1/accounts/lookup` (account + customer via CXACAIX) + screen COACTVW |
| COACTUPC | online | account-service | `POST /api/v1/accounts/lookup`, `PUT /api/v1/accounts` + screen COACTUP |
| COCRDLIC | online | card-service | `POST /api/v1/cards/search` (account/card filters and keyset cursor in the body) + screen COCRDLI |
| COCRDSLC | online | card-service | `POST /api/v1/cards/lookup` (account + card number in the body) + screen COCRDSL |
| COCRDUPC | online | card-service | `POST /api/v1/cards/lookup`, `PUT /api/v1/cards` (card number in the body) + screen COCRDUP |
| COTRN00C | online | transaction-service | `GET /api/v1/transactions` (keyset page) + screen COTRN00 |
| COTRN01C | online | transaction-service | `GET /api/v1/transactions/{tranId}` + screen COTRN01 |
| COTRN02C | online | transaction-service | `POST /api/v1/transactions` (card/account via account-service) + screen COTRN02 |
| COBIL00C | online | transaction-service | `POST /api/v1/bill-payments/lookup`, `POST /api/v1/bill-payments` + screen COBIL00 |
| CORPT00C | online | batch-service | `POST /api/v1/reports/transactions` (launches TRANREPT only) + screen CORPT00 |
| CSUTLDTC | subprogram | carddemo-common | `Csutldtc.validate` (`com.carddemo.common.cobol.date`), one implementation for every caller (L34) |
| CBTRN02C | batch | batch-service | Job `POSTTRAN` |
| CBACT04C | batch | batch-service | Job `INTCALC` |
| CBTRN03C | batch | batch-service | Job `TRANREPT` |
| CBSTM03A | batch | batch-service | Job `CREASTMT` |
| CBSTM03B | subprogram | batch-service | Readers used by `CREASTMT` (TRNXFILE/XREFFILE/CUSTFILE/ACCTFILE access) |
| CBTRN01C | batch | batch-service | Job `CBTRN01C` (CLI only; no JCL on main) |
| CBACT01C | batch | batch-service | Job `READACCT` (COBDATFT re-expressed in Java) |
| CBACT02C | batch | batch-service | Job `READCARD` |
| CBACT03C | batch | batch-service | Job `READXREF` |
| CBCUS01C | batch | batch-service | Job `READCUST` |
| CBEXPORT | batch | batch-service | Job `CBEXPORT` |
| CBIMPORT | batch | batch-service | Job `CBIMPORT` |
| COBSWAIT | batch | batch-service | Tasklet `WAITSTEP` (MVSWAIT re-expressed as a bounded sleep) |

COCRDSEC (transaction CDV1) is defined in the CSD with no source in `app/cbl` and is not migrated.
COPAUS0C, COTRTLIC and COTRTUPC appear in the menu tables but live in the optional extensions (d-scope);
their menu entries are shown disabled with the COBOL "not installed" message.

## 7. Screens, transactions and routes

`MAP` is the BMS mapset, `Tran` the CICS transaction. Every screen keeps the BMS field order, labels and messages
(d-ui-style); the look is a modern responsive form. PF keys are buttons with the original key as a keyboard
shortcut (§8).

| Mapset | Map | Tran | Program | Route | Role |
|---|---|---|---|---|---|
| COSGN00 | COSGN0A | CC00 | COSGN00C | `/signon` | public |
| COMEN01 | COMEN1A | CM00 | COMEN01C | `/menu` | U, A |
| COADM01 | COADM1A | CA00 | COADM01C | `/admin` | A |
| COACTVW | CACTVWA | CAVW | COACTVWC | `/accounts/view` | U, A |
| COACTUP | CACTUPA | CAUP | COACTUPC | `/accounts/update` | U, A |
| COCRDLI | CCRDLIA | CCLI | COCRDLIC | `/cards` | U, A |
| COCRDSL | CCRDSLA | CCDL | COCRDSLC | `/cards/view` | U, A |
| COCRDUP | CCRDUPA | CCUP | COCRDUPC | `/cards/update` | U, A |
| COTRN00 | COTRN0A | CT00 | COTRN00C | `/transactions` | U, A |
| COTRN01 | COTRN1A | CT01 | COTRN01C | `/transactions/view` | U, A |
| COTRN02 | COTRN2A | CT02 | COTRN02C | `/transactions/new` | U, A |
| CORPT00 | CORPT0A | CR00 | CORPT00C | `/reports/transactions` | U, A |
| COBIL00 | COBIL0A | CB00 | COBIL00C | `/bill-payment` | U, A |
| COUSR00 | COUSR0A | CU00 | COUSR00C | `/admin/users` | A |
| COUSR01 | COUSR1A | CU01 | COUSR01C | `/admin/users/new` | A |
| COUSR02 | COUSR2A | CU02 | COUSR02C | `/admin/users/update` | A |
| COUSR03 | COUSR3A | CU03 | COUSR03C | `/admin/users/delete` | A |
| — | — | CDV1 | COCRDSEC | not migrated (no source) | — |

Selected keys replace `CDEMO-ACCT-ID` / `CDEMO-CARD-NUM` in the COMMAREA. Account and card numbers never appear in a
URL path or query (browser history, proxy logs): they travel in React Router `location.state` and request bodies,
including search filters and page cursors, which is why lookups and COCRDLIC's browse are `POST`. nginx and service
logs mask 11–19 digit runs. User ids and TRAN-IDs may appear in URLs.

## 8. CICS → Java/React mapping

Detail in [ADR-0005](../adr/0005-cics-to-rest-mapping.md), [ADR-0006](../adr/0006-optimistic-locking-for-read-update-rewrite.md),
[ADR-0007](../adr/0007-error-envelope-resp-codes-and-abends.md).

| CICS / COBOL construct | Target |
|---|---|
| COMMAREA `CARDDEMO-COMMAREA` (COCOM01Y) | `CDEMO-USER-ID` / `CDEMO-USER-TYPE` → claims of the signed session token (JWT). Customer/account/card keys → request DTO fields and router state; never in URLs. `CDEMO-FROM-PROGRAM` / `CDEMO-FROM-TRANID` → React Router `location.state.from` (back target for PF3). `CDEMO-LAST-MAP*` → not needed. |
| Pseudo-conversational `RETURN TRANSID` + `RECEIVE MAP` / `SEND MAP` | Stateless REST: first display (`EIBCALEN = 0` / `CDEMO-PGM-ENTER`) = a read: `GET`, or the safe `POST …/lookup` when the key is an account or card number (§7); ENTER on a re-entered screen (`CDEMO-PGM-REENTER`) = the read again or `POST`/`PUT`/`DELETE` for a change. No server session. |
| `SEND MAP … ERASE` with `WS-MESSAGE` / `ERRMSGO` | Response body field `message` (info) or the error envelope (`message`, `fieldErrors`). |
| Cursor positioning (`MOVE -1 TO …L`) | `fieldErrors[0].field` → React focuses that input. |
| `READ … UPDATE` + `REWRITE` | JPA `@Version`; the read (GET or lookup) returns `version`, PUT requires it; mismatch → 409 `CHANGED` with the COBOL text (L18). |
| `WRITE` with `DUPREC`/`DUPKEY` | Unique constraint → 409 `DUPREC`. |
| `STARTBR`/`READNEXT`/`READPREV`/`ENDBR` | Keyset pagination: `startKey`, `direction` (FORWARD/BACKWARD) and `size` as query parameters, or in the POST body where the key is an account or card number (COCRDLIC), with `COLLATE "C"` ordering (L11, L19); page size = BMS row count. |
| `RESP(WS-RESP-CD)` + `EVALUATE DFHRESP(…)` | One `CicsResp` enum → HTTP status through the error envelope (§9). |
| `HANDLE ABEND` / `ABEND ABCODE` / `CEE3ABD` | Online: logged 500 `ABEND`. Batch: step `FAILED`, process exit code 16, never a skipped record (L21). |
| `SYNCPOINT` / `SYNCPOINT ROLLBACK` | `@Transactional` boundary per request; rollback on any exception. |
| `XCTL PROGRAM(…)` | React Router `navigate()` to the target screen's route. |
| `LINK` / `CALL` (CSUTLDTC, CBSTM03B) | Plain Java method call inside the service. |
| `ASSIGN`, `ASKTIME`, `FORMATTIME` | Injected `java.time.Clock` (frozen in golden-set runs). |
| `WRITEQ TD QUEUE('JOBS')` (CORPT00C → internal reader) | `POST /api/v1/reports/transactions` → batch-service launches `TRANREPT` with validated dates. |
| `INQUIRE` (COMEN01C checks a program is installed) | Menu entry for an extension program is disabled. |
| PF keys | Default: ENTER = submit, PF3 = back to `from` (or menu), PF4 = clear, PF5 = save/confirm delete, PF7/PF8 = page back/forward, PF12 = cancel. Each screen follows its program's `EVALUATE EIBAID`, which wins over the default: on PF3, COUSR02C `UPDATE-USER-INFO` runs before going back, so its PF3 saves. Buttons plus `F3`… keyboard shortcuts. |
| BMS attributes (protected, bright, colour) | Read-only inputs, emphasis and error styling; no 3270 colours. |
| `CEMT SET FILE CLOSED/OPEN` (CLOSEFIL/OPENFIL) | Batch window: rows in `batch.batch_window`, one per flow job instance (kept across restarts of that instance), naming the closed files (CLOSEFIL closes TRANSACT, CCXREF, ACCTDAT, CXACAIX, USRSEC); OPENFIL deletes only its own instance's row, so a file reopens when no flow holds it. An instance whose latest execution is marked `ABANDONED` no longer counts: its row stays in the table but closes nothing. Files open and close only through the jobs: operators run `--job=CLOSEFIL` / `--job=OPENFIL` from the batch CLI (a standalone OPENFIL reopens what standalone CLOSEFIL runs closed), and window state is read only through the internal `closed-files` endpoint. CLOSEFIL and OPENFIL steps run again on every restart (`allowStartIfComplete`), so a restarted flow re-closes its files even if its row was cleared. The window applies to the online screen APIs only (`/internal/v1/**` is exempt); auth-service holds USRSEC, so sign-on answers 503 `NOTOPEN` while it is closed, as COSGN00C's read would fail. Each online service polls `closed-files` with its own service token, and a failed poll counts all its files as closed (residual-risks R13). While set, every online request that reads or writes a closed file returns 503 `NOTOPEN`, as a CICS file request on a closed file fails; CUSTDAT and CARDDAT stay available. |

## 9. Error envelope and RESP codes

Every non-2xx response from every service has this body (`application/problem+json` compatible):

```json
{
  "status": 409,
  "code": "CHANGED",
  "message": "Record changed by some one else. Please review",
  "program": "COACTUPC",
  "paragraph": "9700-CHECK-CHANGE-IN-REC",
  "fieldErrors": [{ "field": "acctCreditLimit", "message": "..." }],
  "traceId": "4bf92f3577b34da6a3ce929d0e0e4736"
}
```

| COBOL condition | `code` | HTTP | Example |
|---|---|---|---|
| `DFHRESP(NORMAL)` | — | 200 / 201 / 204 | — |
| `DFHRESP(NOTFND)` | `NOTFND` | 404 | COTRN01C `READ-TRANSACT-FILE` "Transaction ID NOT found..." |
| `DFHRESP(DUPREC)` / `DFHRESP(DUPKEY)` | `DUPREC` | 409 | COUSR01C `WRITE-USER-SEC-FILE` "User ID already exist..." |
| `DFHRESP(ENDFILE)` | — | 200 with the rows read before end of file; only the exhausted direction's flag is false (`hasNext` forward, `hasPrev` backward); `message` set | COTRN00C `READNEXT-TRANSACT-FILE` "You have reached the bottom of the page..." |
| Record changed between screens | `CHANGED` | 409 | COACTUPC `9700-CHECK-CHANGE-IN-REC`, COCRDUPC `9300-CHECK-CHANGE-IN-REC` |
| Edit failure (`WS-ERR-FLG` / `INPUT-ERROR`) | `VALIDATION` | 400 | COTRN02C `VALIDATE-INPUT-DATA-FIELDS` |
| Sign-on rejected | `SIGNON_FAILED` | 401 | COSGN00C `READ-USER-SEC-FILE` "Wrong Password. Try again ..." |
| No / expired token | `NOTAUTH` | 401 | — |
| Role not allowed (user type) | `NOTAUTH` | 403 | COMEN01C `PROCESS-ENTER-KEY` admin-only option |
| Batch window open (file closed, read or write) | `NOTOPEN` | 503 | CLOSEFIL |
| `WHEN OTHER` RESP | `IOERR` | 500 | COSGN00C `READ-USER-SEC-FILE` "Unable to verify the User ..." (logged at ERROR) |
| ABEND / unhandled exception | `ABEND` | 500 | COACTUPC `ABEND-ROUTINE` (logged at ERROR with program, paragraph, traceId) |

Messages are copied from the COBOL source (L28). Validation runs in COBOL edit order and returns the first error
as `message`; all field errors found up to that point are in `fieldErrors`.

## 10. Security

[ADR-0008](../adr/0008-security-bcrypt-jwt-and-server-side-roles.md).

- **Passwords.** USRSEC `SEC-USR-PWD` is plaintext `PIC X(08)`. The loader hashes it with BCrypt (cost 12) on load;
  plaintext is never stored, logged or copied into seed files. COSGN00C `PROCESS-ENTER-KEY` upper-cases the input, so
  migrated passwords are hashed upper-cased and keep the mainframe's case-insensitive sign-on. Passwords set after
  migration (COUSR01C `WRITE-USER-SEC-FILE`, COUSR02C `UPDATE-USER-INFO`) are hashed as typed and are case-sensitive
  (decision d-password-case). `auth.users.password_case_folded` tells them apart: the loader sets it to `true`, and
  every later password write sets it to `false`. Sign-on upper-cases the input before verifying only when the flag is
  `true`. The user id is still upper-cased. COUSR02C re-hashes only when the submitted password does not verify against
  the stored hash in the row's mode, so a name edit with a lower-case variant of a migrated password keeps the hash (L33).
  The hash cannot prefill the password field as COUSR02C `PROCESS-ENTER-KEY` did, so the lookup never returns it and a
  blank password on `PUT` keeps the current hash (logged as R4).
  The deviation is logged in [residual-risks.md](residual-risks.md).
- **Sign-on** issues an RS256 JWT: `sub` = user id, `typ` = `A`|`U`, `tv` = token version, 30-minute expiry, no refresh
  (sign on again). auth-service publishes the public key at `/.well-known/jwks.json`; the other services verify with
  Spring Security's resource server. The private key comes from the environment; non-`local` profiles fail start-up
  without it (L36).
- **Roles** are enforced on the server: `ROLE_ADMIN` (type A) includes `ROLE_USER` (type U). User admin, admin menu
  and generic batch launch need A. Admin operations re-read the caller's row (type and `token_version`) before acting,
  so a demoted or deleted admin loses access at once (L35).
- **Revocation.** Changing a user's type or password, or deleting the user, bumps `token_version`. Every service
  checks the token's `tv` against auth-service `GET /internal/v1/users/{userId}/token-version` (cached for at most
  30 seconds) on each request; a mismatch is 401 `NOTAUTH`, so a stolen or stale token stops working on ordinary
  endpoints within 30 seconds, not at expiry.
- **Service-to-service.** `/internal/v1/**` needs a service JWT from auth-service's client-credentials endpoint
  (secrets from env). Only batch-service job executions get the `BATCH` identity (L37).
  `POST /oauth2/token` (HTTP Basic client id/secret, `grant_type=client_credentials`, `audience=<service>`) issues an
  RS256 JWT with JOSE `typ` `svc+jwt`, `iss` `carddemo-auth-service`, `sub` = client id, `aud` = target service, `idn`
  = identity and at most five minutes of life, signed with the same key published at `/.well-known/jwks.json`.
  batch-service asks for `identity=BATCH` with `job_name` and `job_execution_id` only while a Spring Batch job runs,
  and caches that token no longer than the execution; the token carries them as `job` and `jobExecutionId`, and the
  receiving service logs them with each internal call. auth-service does not check that the job is live (residual risk
  R8). Any other client,
  or batch-service without a job, gets its own client id as identity. Client secrets (`carddemo.auth.clients.<svc>.secret`
  and `carddemo.internal-auth.client-secret`) and the signing key come from env or the secrets directory; Compose
  generates them when unset. The one `carddemo-common` filter rejects a missing, malformed, expired, foreign-key,
  wrong-audience or end-user token on `/internal/v1/**` with 401 `NOTAUTH` in the `ErrorEnvelope`, and any service
  token on other paths; `@InternalApi(callers = ...)` on the handler then allows or refuses (403) the identity. Callers
  use `InternalApiClients`, which fetches, caches and refreshes the token and retries once on 401. The
  `internalEndpointsDeclareCallers` traceability rule fails the build for an `/internal/v1` handler without
  `@InternalApi`, every service's `InternalApiAuthIT` (`g-internal-auth`) probes each mapped internal endpoint, and
  the architecture check fails if a web proxy config routes `/internal`, `/oauth2` or `/.well-known`.
- **Batch launch.** `/api/v1/batch/**` needs A; CORPT00C's report request needs U and can only start TRANREPT (L38).

## 11. Batch

[ADR-0010](../adr/0010-batch-spring-batch-flow-and-triggers.md). Jobs are named after the JCL member; steps after
the JCL step. Business-day parameters (`PARM-DATE`, report window) are resolved once per execution and passed to
every step (L15). Datasets and GDGs live on the `datasets` volume with a catalog in `batch.dataset_generation`;
each DD has an explicit record format (L24).
The batch framework (CLI, return codes, restart, GDG catalog, IDCAMS steps) and the mapping of every IDCAMS
step are in [jcl-mapping.md](jcl-mapping.md).

Flows (from `app/scheduler/CardDemo.controlm` and `CardDemo.ca7`):

| Flow | Steps | Default trigger |
|---|---|---|
| `NIGHTLY` (s4.7, job `com.carddemo.batch.schedule`) | CLOSEFIL → TRANBKP → DISCGRP → POSTTRAN → INTCALC (monthly cycle date) → COMBTRAN → CREASTMT (monthly cycle date) → TRANREPT → WAITSTEP → OPENFIL, one window for the whole cycle | cron `carddemo.batch.schedule.nightly.cron` (off by default) or CLI `--job=NIGHTLY` |
| `dailyTransactionBackup` | CLOSEFIL → TRANBKP → WAITSTEP → OPENFIL | cron, daily 23:00 |
| `dailyPosting` (CA-7) | CLOSEFIL → POSTTRAN → WAITSTEP → OPENFIL | cron, daily |
| `weeklyDisclosureGroupsRefresh` | CLOSEFIL → DISCGRP → WAITSTEP → OPENFIL | cron, Saturday 23:00 |
| `monthlyInterestCalculation` | CLOSEFIL → INTCALC → COMBTRAN → WAITSTEP → OPENFIL | cron, monthly |
| `statements` (CA-7) | CLOSEFIL → CREASTMT → WAITSTEP → OPENFIL (TXT2PDF1 deferred) | after `monthlyInterestCalculation` |
| `referenceRefresh` (CA-7) | CLOSEFIL → TRANTYPE → TRANCATG → TCATBALF → WAITSTEP → OPENFIL (the SCHID 030, 031 and 032 loads, run in one window) | cron, with `dailyPosting` |
| `extracts` (CA-7) | CLOSEFIL → READACCT → READCARD → READCUST → READXREF → WAITSTEP → OPENFIL | after `referenceRefresh` completes (CA-7: the SCHID 032 WAITSTEP after TCATBALF triggers the CLOSEFIL before READACCT); not started if it fails |
| `categoryBalanceReport` (CA-7 SCHID 031) | CLOSEFIL → PRTCATBL → WAITSTEP → OPENFIL | after `statements` (its OPENFIL triggers the next CLOSEFIL) |
| `goldenChain` (verification) | POSTTRAN → TRANBKP → INTCALC → COMBTRAN → TRANREPT → CREASTMT | CLI only |

`NIGHTLY` chains the existing jobs, each as its own job instance (`ChainedJobStep`), and stands in for the daily,
weekly and monthly rows above when they run as one nightly cycle. Its identity is `CYCLE-DATE` (INTCALC's PARM-DATE
is `yyyymmdd00` of it), `DALYTRAN-INSTANCE` and any other `--param` given (a rerun repeats them all; a refused new
cycle names the failed one's), with POSTTRAN given `DALYTRAN-INSTANCE` explicitly and TRANREPT the cycle's month to date
unless `START-DATE`/`END-DATE` are passed (the cron trigger names the latest
staging not yet posted, or `NONE` when nothing is staged). `--param=DALYTRAN-INSTANCE=NONE` (s4.9) runs the cycle with
nothing to post: POSTTRAN is skipped with RC 0 and logged, as CBTRN02C on an empty DALYTRAN posts nothing and ends
RC 0, and every other job runs as usual, so a month-end date with nothing staged still gets INTCALC and CREASTMT. A
`CYCLE-DATE` is cycled once: a new cycle for a date that already has a cycle instance (any status, any staging) is
refused before CLOSEFIL runs, so a second trigger for the date neither posts nor charges interest again; a rerun of
the date's own cycle is not. The cron trigger starts nothing for a date that already has a cycle (a failed `NONE` cycle
is rerun by an operator, as any other) nor while a failed POSTTRAN holds a staging it claimed but did not post. INTCALC and CREASTMT run only when `CYCLE-DATE` is the monthly cycle date
(`carddemo.batch.schedule.monthly-cycle`: `MONTH-END-BUSINESS-DAY`, the default, `MONTH-END` or a day of the month);
on other nights they are skipped with RC 0 and logged, as CA-7 skips a job not scheduled that day, and COMBTRAN
restores TRANBKP's backup with an empty SORTIN2. A job that abends or ends above RC 4 fails the cycle with the CICS files still closed;
launching the same parameters again reruns the cycle from that job through the job's own restart (INTCALC from STEP15
and its TCATBALF snapshot, TRANBKP from its STEP05 delete). A job that ended above RC 4 without abending is complete,
so the rerun resubmits it as a new instance (`CHAIN-ATTEMPT=2`, ...). OPENFIL runs only after every job ended RC 4
or less. A job that ends above RC 4 again on every resubmission (COMBTRAN's REPRO keeps the keys it already loaded)
needs an operator: abandoning the cycle releases its window, as for any abandoned flow. A new cycle is refused while an
earlier one did not complete (rerun or abandon it first) or names a DALYTRAN staging that does not exist or that POSTTRAN
already claimed, before CLOSEFIL runs. COMBTRAN reads this cycle's TRANBKP and INTCALC generations by path, not
whatever `(0)` is newest. A PostgreSQL advisory
lock (`BatchCycleLock`) refuses a cycle while another runs (NOT RUN RC 16). KSDSs a job reads after an earlier job of
the cycle rewrote them (TCATBALF and ACCTDATA after POSTTRAN, TRANSACT after COMBTRAN) are unloaded from their owning
services into `datasets/NIGHTLY/I<instance>/` just before that job; XREFFILE, CUSTFILE, TRANTYPE, TRANCATG and DISCGRP
are DDs of the cycle (the cron trigger reads them from `carddemo.batch.schedule.nightly.inputs`). Example:
`--job=NIGHTLY --param=CYCLE-DATE=2022-07-29 --param=DALYTRAN-INSTANCE=<id> --dd=XREFFILE=… --dd=CUSTFILE=…
--dd=TRANTYPE=… --dd=TRANCATG=… --dd=DISCGRP=…` (2022-07-29 is July 2022's month-end business day, so INTCALC
and CREASTMT run; another date runs them with `--carddemo.batch.schedule.monthly-cycle=<day>`).

Cron is off by default in the `local` profile. CLI: `java -jar batch-service.jar --job=POSTTRAN --dd=DALYREJS=… --parm=…` (DALYTRAN is staged by data-loader)
exits with the job's return code. Financial and load jobs (POSTTRAN, INTCALC, COMBTRAN, TRANBKP, CREASTMT and the
load jobs) are keyed by business date (INTCALC by cycle month), so a second launch for a period that already **completed** is refused (L22).
Relaunching a `FAILED` or `STOPPED` instance with the same parameters (CLI, HTTP or the flow) is a Spring Batch
restart from the last committed chunk (INTCALC restarts its step from the beginning, §5.2). Every write a chunk makes is
idempotent by its key, so replaying a chunk whose commit succeeded before the checkpoint failed is safe. Clock values
are resolved once per job instance and reused on restart. Report and extract
jobs (TRANREPT, PRTCATBL, READ*, CBEXPORT) are keyed by their run parameters plus a request id, so two TRANREPT
requests with different date windows on the same day both run.

### 11.1 JCL disposition

| JCL member | Disposition |
|---|---|
| POSTTRAN | Job `POSTTRAN` (CBTRN02C) |
| INTCALC | Job `INTCALC` (CBACT04C) |
| COMBTRAN | Job `COMBTRAN` (SORT BKUP(0)+SYSTRAN → `TRANSACT.COMBINED(+1)`, then REPRO into TRANSACT through transaction-service bulk insert: existing keys are kept and reported as duplicates, nothing is deleted) |
| TRANBKP | Job `TRANBKP`, in the JCL's order: STEP05R unloads TRANSACT in key order (transaction-service `GET /internal/v1/bulk-loads/transactions`) to `TRANSACT.BKUP(+1)` and catalogs the generation only when the write completes; only then does STEP05 call transaction-service `POST /internal/v1/bulk-loads/transactions/delete` (`@InternalApi(BATCH)`) with that generation's records, deleting exactly those keys, as STEP05/STEP10 delete and redefine the cluster. The delete is idempotent and a posting stored between unload and delete survives (COMBTRAN later loads BKUP(0) + SYSTRAN into the table). A restart after a failed delete reruns only STEP05 against the same generation; a restarted STEP05R that finds its instance's generation cataloged keeps it, so a restart never writes a second generation |
| TRANREPT | Job `TRANREPT` (unload TRANSACT to `TRANSACT.BKUP(+1)` as STEP05R does, so it becomes the BKUP(0) that COMBTRAN reads; SORT with date window; CBTRN03C). The CORPT00C launch runs the same job |
| CREASTMT | Job `CREASTMT` (CBSTM03A/CBSTM03B; TRXFL work dataset) |
| PRTCATBL | Job `PRTCATBL` (unload TCATBALF to `TCATBALF.BKUP(+1)`, SORT report) |
| READACCT | Job `READACCT` (CBACT01C) |
| READCARD | Job `READCARD` (CBACT02C) |
| READCUST | Job `READCUST` (CBCUS01C) |
| READXREF | Job `READXREF` (CBACT03C) |
| CBEXPORT | Job `CBEXPORT` |
| CBIMPORT | Job `CBIMPORT` |
| WAITSTEP | Tasklet `WAITSTEP` (COBSWAIT) |
| CLOSEFIL | Tasklet `CLOSEFIL` (set batch window) |
| OPENFIL | Tasklet `OPENFIL` (clear batch window) |
| ACCTFILE | Load job `ACCTFILE` (REPRO `app/data/ASCII` → account-service bulk load) |
| CARDFILE | Load job `CARDFILE` → card-service |
| CUSTFILE | Load job `CUSTFILE` → account-service |
| XREFFILE | Load job `XREFFILE` → account-service |
| TRANFILE | Load job `TRANFILE` → transaction-service |
| TCATBALF | Load job `TCATBALF` → transaction-service |
| DISCGRP | Load job `DISCGRP` → transaction-service |
| TRANTYPE | Load job `TRANTYPE` → transaction-service |
| TRANCATG | Load job `TRANCATG` → transaction-service |
| DUSRSECJ | Load job `DUSRSECJ` → auth-service, BCrypt on load, `local` profile only (L36) |
| DEFGDGB | Flyway seed of `batch.dataset_generation` GDG bases |
| DEFGDGD | Flyway seed of GDG bases (+ IEBGENER backups as generation copies) |
| DALYREJS | Flyway seed of the DALYREJS GDG base |
| REPTFILE | Flyway seed of the TRANREPT GDG base |
| TRANIDX | Flyway non-unique index on the verbatim `TRAN-PROC-TS` text (`COLLATE "C"`, then insert sequence), as the AIX keys all 26 bytes |
| CBADMCDJ | Not migrated: CICS CSD definitions (replaced by §6/§7) |
| DEFCUST | Not migrated: defines an unused cluster |
| ESDSRRDS | Not migrated: ESDS/RRDS demo copies of USRSEC |
| FTPJCL | Not migrated: FTP transfer; datasets are on the shared volume |
| INTRDRJ1 | Not migrated: internal-reader demo (replaced by the batch launch API) |
| INTRDRJ2 | Not migrated: internal-reader demo (replaced by the batch launch API) |
| TXT2PDF1 | Deferred: TSO TXT2PDF of statements; CREASTMT already writes HTML |
| REPROC (proc) | Shared `RepRoStep` (fixed-width copy between datasets / services) |
| TRANREPT (proc) | Same job as `TRANREPT` with overridable SYMNAMES/DATEPARM parameters (CORPT00C) |

## 12. Conventions every ticket follows

- **Traceability** ([ADR-0009](../adr/0009-traceability-to-cobol-program-and-paragraph.md)): every Java class carries
  `@CobolSource(program = "…")` and every method that implements COBOL logic
  `@CobolSource(program = "…", paragraph = "…")`; classes with no COBOL counterpart carry `@NoCobolSource(reason = "…")`.
  Entities carry `@CobolRecord(copybook, record)` and fields `@CobolField("ACCT-CURR-BAL")`. React screens start
  with `/** @cobol COSGN00C PROCESS-ENTER-KEY */`. An ArchUnit test fails the build on a missing or unknown name
  (checked against `inventory.json`).
- **Data types** ([ADR-0012](../adr/0012-data-types-and-persistence-conventions.md)): money `BigDecimal`
  `RoundingMode.DOWN` (L1), columns sized from the landing field (L2), ids `BIGINT` + `CHECK` serialised zero-padded (L3),
  `COLLATE "C"` keys (L11), TRAN-ID sequence (L14).
- **Tests** are named `PROGRAM_PARAGRAPH_behaviour` (L28) and run on PostgreSQL via Testcontainers.
- **Kept COBOL defects, deliberate deviations and open decisions** go in [residual-risks.md](residual-risks.md) with the decision
  (prior-work-lessons §9).
