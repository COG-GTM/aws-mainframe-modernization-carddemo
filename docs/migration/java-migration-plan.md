# CardDemo: COBOL to Java migration plan

Plan for porting the CardDemo COBOL application under `app/` to Java, delivered as a series of small
pull requests that are each safe to merge into `main` on their own. The COBOL under `app/` stays
untouched and remains the behavioral reference until the last phase.

## 1. Starting point

**On `main` today:** the COBOL estate plus `legacylens/` (an estate map). No Java code, no
`.github/workflows`.

| Area | Count | Where |
|---|---|---|
| CICS online programs | 17 (about 12,800 non-comment lines; `COACTUPC` file alone is 4,236) | `app/cbl/CO*.cbl` |
| Batch programs and utilities | 14 (about 5,200 non-comment lines, incl. subprograms `CBSTM03B`, `CSUTLDTC`) | `app/cbl/CB*.cbl`, `COBSWAIT`, `CSUTLDTC` |
| Copybooks / BMS mapsets | 30 / 17 | `app/cpy`, `app/bms`, `app/cpy-bms` |
| JCL members / procs | 38 / 2 | `app/jcl`, `app/proc` |
| VSAM files | 10 KSDS, 3 AIX | defined in `app/jcl/*FILE.jcl`, sample data in `app/data` |
| Assembler | `COBDATFT` (from `CBACT01C`), `MVSWAIT` (from `COBSWAIT`) | `app/asm` |
| Schedules | Control-M and CA-7 | `app/scheduler` |
| Optional extensions | 13 programs on IMS, DB2 and MQ | `app/app-authorization-ims-db2-mq`, `app/app-transaction-type-db2`, `app/app-vsam-mq` |

**Prior attempts in this repo, none merged to `main`:**

| Attempt | What it is | Why it did not land / what we take from it |
|---|---|---|
| `migration/carddemo-java` | Full five-service Spring Boot port with golden-set harness, coverage matrix and residual-risk log | Built on a long-lived integration branch that never merged. The five-service split made bill payment and posting two database transactions (`residual-risks.md` C1). We reuse its findings, not its code. |
| PRs #239 to #266 ("COBOL -> Java 21: <PGM>") | One standalone, framework-free Maven module per program, straight to `main` | Each module re-implements the copybooks, COMMAREA and I/O on its own, so nothing is shared and there is no data layer or runtime. Useful as paragraph-level reference for edge cases. |
| UNT200 board, PRs #267 / #268 | Fresh rebuild on `migrations/carddemo-java-2`: inventory generator and prior-work lessons | Good discovery work; it targets another integration branch. Adopt both PRs, retargeted at `main` (P0.2, P0.3). |

## 2. Decisions (defaults taken; change any before P0.4 starts)

| # | Decision | Default | Why |
|---|---|---|---|
| D1 | Target stack | Java 21, Spring Boot 3.3, Spring Batch, PostgreSQL 16, Flyway, Maven, Testcontainers | Matches the repo blueprint (`mvn -B verify` with `JAVA_HOME=/usr/lib/jvm/java-21-openjdk-amd64`) and prior conventions. |
| D2 | Shape | **One deployable modular monolith**: modules `common`, `data`, `batch`, `online`, `app` under `modernization/` | Posting (`CBTRN02C`), interest (`CBACT04C`) and bill payment (`COBIL00C`) update accounts and transactions together; one database transaction reproduces the CICS syncpoint. Modules keep boundaries so services can be split later. |
| D3 | Where PRs land | Directly on `main`, additive only, under `modernization/` and `docs/migration/` | No integration branch to drift. Each PR builds and tests in CI; nothing runs in production, so merging one cannot break the COBOL. |
| D4 | Screens | REST API replaces BMS/3270 (one endpoint per CICS transaction, `WS-MESSAGE` becomes the error body, PF7/PF8 become paging, COMMAREA becomes a signed token plus request fields). A web UI is an optional phase (P5). | The request is "COBOL to Java"; the API is what parity is checked against. |
| D5 | Parity oracle | Batch: the unmodified COBOL compiled with GnuCOBOL (`cobc -x -std=ibm`) on the sample data, outputs compared byte for byte. Online: flow tests whose expected messages are read from the COBOL source (no CICS runtime here). | Proven on the earlier branch; `cobc` is on the build image. |
| D6 | Known COBOL defects | Keep for parity, record each as a deviation with a test (e.g. `CBACT04C` never rewrites the last account; `COCRDUPC 1230-EDIT-NAME` rejects apostrophes) | A fix is then a separate, reviewed PR whose expected golden diff is checked in. |
| D7 | Scope | Core app (31 programs) first; extensions are P6 | The extensions need IMS/MQ emulation and are not reached by the core flows. |

## 3. Rules every PR follows

1. Additive: touches only `modernization/`, `docs/migration/`, `scripts/` or `.github/`; never edits `app/`.
2. Green on its own: from P0.4 on, `mvn -B verify` (and the golden-set job once it exists) passes on the PR head; earlier docs-only PRs pass their own checks.
3. One capability or one program per PR, about 600 changed lines or fewer excluding generated fixtures; larger programs are split (see `COACTUPC`).
4. Tests in the same PR: unit tests plus the parity check for that program (golden set for batch, flow tests for online).
5. A parity note in the PR description: paragraphs ported, COBOL behaviors kept, deviations with ids.
6. Tests run on PostgreSQL through Testcontainers, never H2.
7. Money is `BigDecimal` with the copybook scale; COBOL truncation (no `ROUNDED` anywhere in `app/cbl`) is kept unless a deviation says otherwise.

## 4. PR sequence

Each row is one PR. "After" lists the PRs that must be merged first; rows without a dependency between
them can run in parallel.

### Phase 0: foundation

| PR | Title | After | Contents | Proof |
|---|---|---|---|---|
| P0.1 | Add the migration plan | - | This document | Review |
| P0.2 | Add the estate inventory and CI check | P0.1 | Retarget #268 to `main`: `scripts/inventory/`, `docs/migration/inventory.{md,json}`, `inventory` workflow | `build_inventory.py --check` in CI |
| P0.3 | Add prior-work lessons | P0.1 | Retarget #267 to `main`: `docs/migration/prior-work-lessons.md` | Reference check script |
| P0.4 | Scaffold the Maven build, Compose and CI | P0.1 | `modernization/pom.xml`, five empty modules, Spring Boot app with `/actuator/health`, `docker-compose.yml` (PostgreSQL), `modernization-verify` workflow | CI green, health check in a Compose smoke job |
| P0.5 | Build the COBOL data-type library | P0.4 | `common`: PIC X / 9 / S9V99, zoned and packed (`COMP-3`) codecs, `COMP`, EBCDIC cp037, fixed-length record reader/writer driven by a layout | Every file in `app/data/EBCDIC` decodes and re-encodes byte for byte; decoded records match `app/data/ASCII` where a counterpart exists, with the known differences (e.g. ACCTDATA record 49) reported, not masked |
| P0.6 | Build the GnuCOBOL golden-set harness | P0.4 | CI job that compiles the batch programs unmodified, runs each on sample data, stores reference outputs; reference-only compile shims, checked in CI, for the z/OS-only calls (`COBDATFT` from `CBACT01C`, `MVSWAIT` from `COBSWAIT`, the control-block reads in `CBSTM03A`, and the `CBEXPORT`/`CBIMPORT` index key that GnuCOBOL needs inside the record, redeclared as a subfield of the 500-byte record at the `CVEXPORT` offset and width of `EXPORT-SEQUENCE-NUM`, bytes 28-31 `PIC 9(9) COMP`, so record bytes are unchanged); compare tool with the three allowed masks (wall-clock timestamps, FILLER, stamped `PROC-TS`); variable-length outputs (e.g. READACCT `VBRCFILE`) are compared record by record after stripping each platform's length prefix | Harness self-test: COBOL vs COBOL is a zero diff |

### Phase 1: data (VSAM to PostgreSQL)

| PR | Title | After | Contents | Proof |
|---|---|---|---|---|
| P1.1 | Migrate reference tables | P0.5 | Flyway + entities + loader for TRANTYPE, TRANCATG, DISCGRP (`CVTRA03Y`, `CVTRA04Y`, `CVTRA02Y`) | Load then reconcile field by field with `app/data` |
| P1.2 | Migrate customers, accounts, cards, xref | P1.1 | `CVCUS01Y`, `CVACT01Y`, `CVACT02Y`, `CVACT03Y`; KSDS keys become primary keys, AIX become indexes; `COLLATE "C"` on text keys | Reconciliation test; AIX browse order test |
| P1.3 | Migrate transactions and category balances | P1.2 | `CVTRA05Y`, `CVTRA01Y`, `CVTRA06Y` | Reconciliation test |
| P1.4 | Migrate the user security file | P1.1 | `CSUSR01Y`; passwords hashed with BCrypt on load | Loader test; no plaintext stored |
| P1.5 | Build the table-to-file unloader | P1.3, P1.4 | Writes any table back to its fixed-length copybook layout | Load then unload equals the EBCDIC source file byte for byte (ASCII samples, which are trimmed lines, compared after the same trim); USRSEC compares every field except the password, which is stored only as a hash (P1.4) |

### Phase 2: batch (one job per PR, golden set per PR)

| PR | Title | After | COBOL | Proof |
|---|---|---|---|---|
| P2.1 | Build the batch job framework | P1.5, P0.6 | Spring Batch jobs keyed by JCL member name, DD to file mapping, GDG generations as an ordered list, return codes and abends, CLI launcher | Framework tests |
| P2.2 | Port the simple file readers | P2.1 | `CBACT02C` (READCARD), `CBACT03C` (READXREF), `CBCUS01C` (READCUST) | Golden set (SYSOUT) |
| P2.3 | Port the account reader | P2.1 | `CBACT01C` (READACCT) with `COBDATFT` replaced by `java.time` | Golden set + edge set |
| P2.4 | Port transaction posting | P2.1 | `CBTRN02C` (POSTTRAN, 731 lines) | Golden set: TRANSACT, DALYREJS, TCATBALF, ACCTFILE |
| P2.5 | Port interest calculation | P2.4 | `CBACT04C` (INTCALC, 652 lines) | Golden set: SYSTRAN, ACCTFILE, TCATBALF |
| P2.6 | Port backup and combine | P2.5 | TRANBKP + COMBTRAN (SORT and IDCAMS steps, GDG `TRANSACT.BKUP`) | Golden set incl. seeded prior rows |
| P2.7 | Port the transaction report | P2.6 | `CBTRN03C` (TRANREPT) with date window as a job parameter | Golden set, both windows |
| P2.8 | Port statements | P2.6 | `CBSTM03A` + `CBSTM03B` (CREASTMT), plus the TXT2PDF1 step that CA-7 runs after it (statement text to PDF in Java) | Golden set: STMTFILE, HTMLFILE; PDF page-text check against the STMTFILE text the golden set produced (no z/OS converter here) |
| P2.9 | Port export and import | P2.1 | `CBEXPORT`, `CBIMPORT` | Golden set + round trip |
| P2.10 | Port the remaining utilities | P2.1 | `CBTRN01C`, `COBSWAIT` (WAITSTEP), PRTCATBL, DISCGRP/TCATBALF and the other define/load-only JCL mapped to the loader | Job tests; data-definition reconciliation |
| P2.11 | Orchestrate the batch schedule | P2.4 to P2.10 | Each Control-M/CA-7 schedule as its own Spring Batch flow with its own cron (daily backup CLOSEFIL → TRANBKP → WAITSTEP → OPENFIL, weekly disclosure-group refresh on its own cron until P6 adds `MNTTRDB2` as its upstream step, the interest and posting chain) plus a CLI; full-chain golden set that seeds TRANSACT, runs TRANBKP, then POSTTRAN → INTCALC → COMBTRAN → TRANREPT → CREASTMT in CI | Full-chain golden set; COMBTRAN asserted to read the generation TRANBKP wrote |

### Phase 3: online (CICS transactions to REST), can run in parallel with phase 2 after P1.4

| PR | Title | After | COBOL | Proof |
|---|---|---|---|---|
| P3.1 | Build the online framework and sign-on | P1.4 | `COSGN00C`, `COMEN01C`, `COADM01C`; token replaces COMMAREA user fields, error body for `WS-MESSAGE` (sign-on returns one generic message for unknown user and wrong password, a recorded deviation from `COSGN00C` to avoid user enumeration), menu options that point to the P6 extensions answer "not installed", paging for PF7/PF8, `CSUTLDTC` date validation | Flow tests: sign-on, menus by user type |
| P3.2 | Port user administration | P3.1 | `COUSR00C` to `COUSR03C` | Flow tests per screen |
| P3.3 | Port account view | P3.1, P1.2 | `COACTVWC` | Flow tests |
| P3.4 | Port account update validation | P3.3 | `COACTUPC` edit paragraphs (`1200-EDIT-MAP-INPUTS` and its children) as a validator | One test per edit message |
| P3.5 | Port account update | P3.4 | `COACTUPC` write path (`9600-WRITE-PROCESSING`, `9700-CHECK-CHANGE-IN-REC`), optimistic lock replaces `READ UPDATE` | Flow tests incl. concurrent change |
| P3.6 | Port card list and view | P3.1, P1.2 | `COCRDLIC`, `COCRDSLC` | Flow tests incl. paging and filters |
| P3.7 | Port card update | P3.6 | `COCRDUPC` | Flow tests |
| P3.8 | Port transaction list and view | P3.1, P1.3 | `COTRN00C`, `COTRN01C` | Flow tests |
| P3.9 | Port transaction add | P3.8 | `COTRN02C`; TRAN-ID from a sequence (deviation) | Flow tests |
| P3.10 | Port bill payment | P3.9 | `COBIL00C` in one database transaction; TRAN-ID from the same sequence as P3.9 (COBOL used max+1 here too) | Flow tests incl. rollback |
| P3.11 | Port report submission | P3.1, P2.7 | `CORPT00C` starts TRANREPT asynchronously | Flow test: submit, poll, output |

### Phase 4: prove parity and hand over

| PR | Title | After | Contents |
|---|---|---|---|
| P4.1 | Run the golden set on EBCDIC data | P2.11 | Same chain fed the EBCDIC sample files through P0.5 |
| P4.2 | Publish the coverage matrix and residual risks | P4.1, every P2 and P3 PR | Every program and JCL member mapped to its Java counterpart and proof; generated, checked in CI |
| P4.3 | Verify a clean-checkout run | P4.1, P4.2 | Runbook: `docker compose up`, load, run the schedule, call the API |

### Optional phases

- **P5, web UI:** one PR per screen group (sign-on and menus, accounts, cards, transactions, users, reports) on top of the phase 3 API.
- **P6, extensions:** transaction types on DB2 (`COTRTLIC`, `COTRTUPC`, `COBTUPDT`), pending authorizations on IMS/MQ (8 programs), VSAM-MQ (`COACCT01`, `CODATE01`). One PR per program pair; open PRs #240, #248, #253, #254, #264, #265 are reference material.

**Total:** 6 + 5 + 11 + 11 + 3 = 36 PRs for the core app. Critical path: P0.4 → P0.5 → P1.1 → P1.2 → P1.3 → P1.5 → P2.1 → P2.4 → P2.5 → P2.6 → P2.7 → P2.11 → P4.2.

## 5. Questions for the owner (defaults apply until answered)

| Item | Options | Default |
|---|---|---|
| Shape (D2) | modular monolith / microservices | modular monolith |
| Web UI (D4) | API only / add React UI (P5) | API first, UI later |
| `CBACT04C` last-account defect | keep / fix | keep, deviation registered |
| `COCRDUPC` apostrophe rule | keep / allow `'` | keep |
| Online TRAN-ID | database sequence / COBOL max+1 | sequence |
| Online input overflow | reject / truncate like COBOL | reject |
| Key collation | ASCII / EBCDIC order | ASCII (`COLLATE "C"`), EBCDIC order tested in P4.1 |
| Open PRs #239 to #266 and the UNT200 branch | close once superseded / keep | close each when its plan PR merges |

## 6. Main risks

- **`COACTUPC` size (4,236 lines):** split into validation and write PRs (P3.4, P3.5).
- **No CICS or LE runtime:** online expectations come from reading the COBOL; `CSUTLDTC` relies on `CEEDAYS` feedback codes that cannot be run here.
- **Enterprise COBOL vs GnuCOBOL:** `TRUNC` options, EBCDIC collation and some file statuses are not proven by the GnuCOBOL oracle.
- **Sample data drift:** a few records differ between `app/data/ASCII` and `app/data/EBCDIC`; P1 reconciliation reports them instead of masking them.
