# Scope, validation and success criteria

Plan step s1.4 (phase *Discover and scope*) of the CardDemo COBOL → Java/React migration on
`migrations/carddemo-java-2`. **Status: draft, waiting for human sign-off (gate `g-scope`).**

Inputs: the estate inventory (`docs/migration/inventory.md` / `inventory.json`, s1.1) and the prior-work
lessons (`docs/migration/prior-work-lessons.md`, s1.2; lesson ids `L1`–`L41` are cited below).
`scripts/scope/check_scope.py` (run in CI) fails if an inventoried program, BMS mapset, JCL job, proc,
VSAM cluster or Assembler routine is missing from the tables in section 1, listed twice, or has no
disposition.

| Decision | Choice |
|---|---|
| d-scope | Core app only (31 programs, 17 screens, VSAM batch) |
| d-validation | Golden-set batch diff plus automated UI flow tests |
| d-baseline | Start fresh from `main` (nothing copied from earlier branches) |
| d-service-shape | Domain services with a schema per service |
| d-ui-style | Same screens and flow with a modern web look |
| d-scheduler | In-app Spring Batch flow with cron and CLI triggers |
| d-deploy | Local Docker Compose stack and CI |

---

## 1. Scope

### 1.1 In one paragraph

Every core COBOL program on `main` is either ported or replaced: the 17 CICS online programs become
Spring Boot domain services plus 17 React screens with the same fields, flow, PF-key actions and
messages; the 12 batch programs and 2 subprograms become Spring Batch jobs (named after their JCL
members) that read and write the same record layouts; the 10 VSAM KSDS clusters and 3 alternate
indexes become PostgreSQL tables and indexes; the CA-7 / Control-M schedules become one in-app
Spring Batch flow with cron and CLI triggers. JCL that only manages z/OS resources (IDCAMS
DEFINE/REPRO, CEMT open/close, GDG bases, CSD definitions) is replaced by Flyway, the data loader and
the batch framework, not ported line for line.

Dispositions used below:

- **Port**: rewritten in Java/React and verified against COBOL behavior.
- **Replace**: the z/OS mechanism is superseded by a target-platform mechanism with the same effect.
- **Drop**: not carried over; the reason is given and the item goes to the residual-risk log (s6.3).

Size: 20,650 COBOL lines (14,739 online, 5,911 batch), 17 BMS maps, 30 copybooks, 38 JCL jobs + 2
procs (inventory summary).

### 1.2 COBOL programs (31)

| Program | Kind | Disposition | Plan step | Target | Verified by |
|---|---|---|---|---|---|
| COSGN00C | online (CC00) | Port | s5.1 | auth service + sign-on screen | UI flow tests |
| COMEN01C | online (CM00) | Port | s5.1 | main menu screen | UI flow tests |
| COADM01C | online (CA00) | Port | s5.1 | admin menu screen | UI flow tests |
| COUSR00C | online (CU00) | Port | s5.1 | user list screen | UI flow tests |
| COUSR01C | online (CU01) | Port | s5.1 | user add screen | UI flow tests |
| COUSR02C | online (CU02) | Port | s5.1 | user update screen | UI flow tests |
| COUSR03C | online (CU03) | Port | s5.1 | user delete screen | UI flow tests |
| COACTVWC | online (CAVW) | Port | s5.2 | account service + account view screen | UI flow tests |
| COACTUPC | online (CAUP) | Port | s5.2 | account update screen | UI flow tests |
| COCRDLIC | online (CCLI) | Port | s5.3 | card service + card list screen | UI flow tests |
| COCRDSLC | online (CCDL) | Port | s5.3 | card view screen | UI flow tests |
| COCRDUPC | online (CCUP) | Port | s5.3 | card update screen | UI flow tests |
| COTRN00C | online (CT00) | Port | s5.4 | transaction service + list screen | UI flow tests |
| COTRN01C | online (CT01) | Port | s5.4 | transaction view screen | UI flow tests |
| COTRN02C | online (CT02) | Port | s5.4 | transaction add screen | UI flow tests |
| COBIL00C | online (CB00) | Port | s5.4 | bill payment screen | UI flow tests |
| CORPT00C | online (CR00) | Port | s5.5 | report submission screen; launches the TRANREPT job through the batch API instead of a TDQ job submit | UI flow tests + golden set (TRANREPT) |
| CBTRN02C | batch (POSTTRAN) | Port | s4.3 | `POSTTRAN` job | golden set |
| CBACT04C | batch (INTCALC) | Port | s4.4 | `INTCALC` job | golden set |
| CBTRN03C | batch (TRANREPT) | Port | s4.5 | `TRANREPT` job | golden set |
| CBSTM03A | batch (CREASTMT) | Port | s4.5 | `CREASTMT` job (text + HTML statements) | golden set |
| CBSTM03B | subprogram | Port | s4.5 | file-access component of `CREASTMT` | golden set (via CBSTM03A) |
| CBACT01C | batch (READACCT) | Port | s4.6 | `READACCT` job (OUTFILE, ARRYFILE, VBRCFILE) | golden set |
| CBACT02C | batch (READCARD) | Port | s4.6 | `READCARD` job | golden set |
| CBACT03C | batch (READXREF) | Port | s4.6 | `READXREF` job | golden set |
| CBCUS01C | batch (READCUST) | Port | s4.6 | `READCUST` job | golden set |
| CBEXPORT | batch (CBEXPORT) | Port | s4.6 | `CBEXPORT` job | golden set |
| CBIMPORT | batch (CBIMPORT) | Port | s4.6 | `CBIMPORT` job | golden set |
| CBTRN01C | batch (no JCL on main) | Port | s4.6 | `CBTRN01C` job, CLI-only (no schedule entry, as on main) | golden set |
| CSUTLDTC | subprogram | Port | s2.4 | one shared date-validation component used by COTRN02C, CORPT00C and CSUTLDPY ports (L34) | unit tests + UI flow tests |
| COBSWAIT | batch (WAITSTEP) | Port | s4.7 | `WAITSTEP` step in each scheduled flow: sleeps for the SYSIN value in centiseconds (business-rules/COBSWAIT.md) | unit tests |

### 1.3 BMS mapsets (17 screens)

Each mapset becomes one React screen with the same fields, field order, PF-key actions and messages
and a modern web look (d-ui-style). It ships in the same plan step as its program.

| Mapset | Program | Disposition | Plan step | Verified by |
|---|---|---|---|---|
| COSGN00 | COSGN00C | Port | s5.1 | UI flow tests |
| COMEN01 | COMEN01C | Port | s5.1 | UI flow tests |
| COADM01 | COADM01C | Port | s5.1 | UI flow tests |
| COUSR00 | COUSR00C | Port | s5.1 | UI flow tests |
| COUSR01 | COUSR01C | Port | s5.1 | UI flow tests |
| COUSR02 | COUSR02C | Port | s5.1 | UI flow tests |
| COUSR03 | COUSR03C | Port | s5.1 | UI flow tests |
| COACTVW | COACTVWC | Port | s5.2 | UI flow tests |
| COACTUP | COACTUPC | Port | s5.2 | UI flow tests |
| COCRDLI | COCRDLIC | Port | s5.3 | UI flow tests |
| COCRDSL | COCRDSLC | Port | s5.3 | UI flow tests |
| COCRDUP | COCRDUPC | Port | s5.3 | UI flow tests |
| COTRN00 | COTRN00C | Port | s5.4 | UI flow tests |
| COTRN01 | COTRN01C | Port | s5.4 | UI flow tests |
| COTRN02 | COTRN02C | Port | s5.4 | UI flow tests |
| COBIL00 | COBIL00C | Port | s5.4 | UI flow tests |
| CORPT00 | CORPT00C | Port | s5.5 | UI flow tests |

Menu options that point outside the core (COMEN01C → COPAUS0C, COADM01C → COTRTLIC / COTRTUPC) stay
visible on the menus but disabled, as architecture.md maps the INQUIRE check, with the COBOL "This
option ... is not installed..." text as their hint. That text is what the CICS programs show when the
program is absent (`COMEN01C` `PROCESS-ENTER-KEY` INQUIRE branch, `COADM01C` `PGMIDERR-ERR-PARA`). The
flow tests check that each entry is disabled and shows the text, and the s6.3 matrix lists this as a
UI deviation.

### 1.4 JCL jobs (38) and procs (2)

| Job | Scheduled | Disposition | Plan step | Target | Verified by |
|---|---|---|---|---|---|
| POSTTRAN | CA-7 | Port | s4.3 | `POSTTRAN` job (CBTRN02C) | golden set |
| INTCALC | Control-M | Port | s4.4 | `INTCALC` job (CBACT04C) | golden set |
| TRANREPT | on demand / CORPT00C | Port | s4.5 | `TRANREPT` job: backup, SORT on the date window, CBTRN03C | golden set |
| CREASTMT | CA-7 | Port | s4.5 | `CREASTMT` job: SORT into TRXFL, CBSTM03A | golden set |
| PRTCATBL | CA-7 | Port | s4.5 | `PRTCATBL` job: TCATBALF backup generation + sorted listing | golden set |
| COMBTRAN | Control-M | Port | s4.6 | `COMBTRAN` job: merge SYSTRAN(0) with TRANSACT.BKUP(0) and reload TRANSACT; COMBTRAN fails without loading anything unless that day's TRANBKP has completed (backup generation cataloged, TRANSACT emptied). It therefore never reads a stale backup or meets existing keys. On the month-end day the scheduler starts the monthly flow only after that day's `dailyTransactionBackup` completes, so it waits rather than fails; the guard still fails a CLI run without the backup | golden set |
| TRANBKP | Control-M | Port | s4.6 | `TRANBKP` job: TRANSACT → TRANSACT.BKUP(+1) generation, then empty TRANSACT (STEP05/STEP10 delete and redefine it), so COMBTRAN's reload does not meet existing keys | golden set |
| READACCT | CA-7 | Port | s4.6 | `READACCT` job (CBACT01C) | golden set |
| READCARD | CA-7 | Port | s4.6 | `READCARD` job (CBACT02C) | golden set |
| READCUST | CA-7 | Port | s4.6 | `READCUST` job (CBCUS01C) | golden set |
| READXREF | CA-7 | Port | s4.6 | `READXREF` job (CBACT03C) | golden set |
| CBEXPORT | on demand | Port | s4.6 | `CBEXPORT` job | golden set |
| CBIMPORT | on demand | Port | s4.6 | `CBIMPORT` job, including the CARDOUT output that CBIMPORT opens (`1100-OPEN-FILES`) but the JCL never allocates; the harness allocates it on both sides, plus one run with CARDOUT unallocated as in the stock JCL (the harness maps GnuCOBOL's `CARDOUT` to a path in a nonexistent directory, so the open cannot fall back to a file in the run directory), where both sides must fail in `1100-OPEN-FILES` before reading any export record | golden set |
| ACCTFILE | on demand | Replace | s3.3 | Flyway schema + data loader (ACCTDATA) | loader reconciliation |
| CARDFILE | on demand | Replace | s3.3 | Flyway schema + data loader (CARDDATA + AIX) | loader reconciliation |
| CUSTFILE | on demand | Replace | s3.3 | Flyway schema + data loader (CUSTDATA) | loader reconciliation |
| XREFFILE | on demand | Replace | s3.3 | Flyway schema + data loader (CARDXREF + AIX) | loader reconciliation |
| TRANFILE | on demand | Replace | s3.3 | Flyway schema + data loader (TRANSACT + AIX) | loader reconciliation |
| TRANIDX | on demand | Replace | s3.1 | PostgreSQL index on `TRAN-PROC-TS` | review |
| DUSRSECJ | on demand | Replace | s3.3 | data loader seeds users with BCrypt hashes behind a local-only flag; the clear-text passwords in the JCL are not copied (L33, L36) | loader reconciliation |
| DISCGRP | Control-M | Replace | s3.3 | data loader refresh job, run from the weekly schedule | loader reconciliation |
| TCATBALF | CA-7 | Replace | s3.3 | data loader refresh job | loader reconciliation |
| TRANCATG | CA-7 | Replace | s3.3 | data loader refresh job | loader reconciliation |
| TRANTYPE | CA-7 | Replace | s3.3 | data loader refresh job | loader reconciliation |
| DEFGDGB | on demand | Replace | s4.1 | generation store in the batch framework (ordered generations, limits from DEFGDGB) | unit tests |
| DEFGDGD | on demand | Replace | s4.1 | generation store + backup generations copied from the TRANTYPE, TRANCATG and DISCGRP sequential seed files (not from the tables), as STEP20/40/60 do | unit tests |
| DALYREJS | on demand | Replace | s4.1 | generation store (DALYREJS base) | unit tests |
| REPTFILE | on demand | Replace | s4.1 | generation store (TRANREPT base; the LIMIT 5 vs 10 conflict is resolved to DEFGDGB's 5 unless sign-off says otherwise) | unit tests |
| CLOSEFIL | CA-7, Control-M | Replace | s4.7 | batch-window guard: every scheduled window that CLOSEFIL brackets, in the CA-7 and the Control-M schedules alike (for example CREASTMT, the daily backup, the weekly disclosure refresh, the monthly interest run), sets a lock (`batch.batch_window`, architecture.md) that makes online screen-API reads and writes of the files CLOSEFIL closes (TRANSACT, CCXREF, ACCTDAT, CXACAIX, USRSEC) answer "unavailable" until OPENFIL's step, as closed CICS files do. Sign-on and the batch recovery APIs are exempt, so an operator can still sign in and clear a stuck window. TRANBKP therefore cannot drop a transaction written after its snapshot | integration test |
| OPENFIL | CA-7, Control-M | Replace | s4.7 | releases the CLOSEFIL batch-window guard | integration test |
| WAITSTEP | CA-7, Control-M | Port | s4.7 | `WAITSTEP` step before OPENFIL in each flow (architecture.md flows) | unit tests |
| CBADMCDJ | on demand | Drop | - | CICS CSD definitions; routes live in Spring and React | - |
| DEFCUST | on demand | Drop | - | defines `AWS.CUSTDATA.CLUSTER`, key 10@0 matches no CVCUS01Y field and no program reads it; CUSTFILE is the real customer load | - |
| ESDSRRDS | on demand | Drop | - | ESDS/RRDS copies of USRSEC that no core program reads | - |
| FTPJCL | on demand | Drop | - | site-specific FTP receive with placeholder host and credentials | - |
| INTRDRJ1 | on demand | Drop | - | internal-reader demo; CORPT00C's job submit is replaced by the batch API (s5.5) | - |
| INTRDRJ2 | on demand (via INTRDRJ1) | Drop | - | internal-reader demo | - |
| TXT2PDF1 | CA-7 | Drop | - | TSO REXX text-to-PDF of the statement file; the HTML statement from CREASTMT is the readable output. **Sign-off question Q1.** | - |

| Proc | Disposition | Plan step | Target | Verified by |
|---|---|---|---|---|
| REPROC | Replace | s4.1 | generic copy step in the batch framework | unit tests |
| TRANREPT | Port | s4.5 | same `TRANREPT` job as the JCL member (one implementation) | golden set |

### 1.5 VSAM clusters (15) and Assembler routines (2)

| Cluster | Disposition | Plan step | Target |
|---|---|---|---|
| AWS.M2.CARDDEMO.ACCTDATA.VSAM.KSDS | Port | s3.1 | account schema table |
| AWS.M2.CARDDEMO.CARDDATA.VSAM.KSDS | Port | s3.1 | card schema table + index for CARDAIX |
| AWS.M2.CARDDEMO.CARDXREF.VSAM.KSDS | Port | s3.1 | account schema table + index for CXACAIX (ADR 0004) |
| AWS.M2.CARDDEMO.CUSTDATA.VSAM.KSDS | Port | s3.1 | account schema table (ADR 0004) |
| AWS.M2.CARDDEMO.DISCGRP.VSAM.KSDS | Port | s3.1 | transaction schema reference table |
| AWS.M2.CARDDEMO.TCATBALF.VSAM.KSDS | Port | s3.1 | transaction schema table |
| AWS.M2.CARDDEMO.TRANCATG.VSAM.KSDS | Port | s3.1 | transaction schema reference table |
| AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS | Port | s3.1 | transaction schema table + index on `TRAN-PROC-TS` |
| AWS.M2.CARDDEMO.TRANTYPE.VSAM.KSDS | Port | s3.1 | transaction schema reference table |
| AWS.M2.CARDDEMO.USRSEC.VSAM.KSDS | Port | s3.1 | auth schema table (BCrypt hash in place of the clear password) |
| AWS.M2.CARDDEMO.EXPORT.DATA | Port | s4.6 | CBEXPORT output file (stays a file, keyed by `EXPORT-SEQUENCE-NUM` at offset 27 as in CVEXPORT; the JCL's `KEYS(4 28)` disagrees and is logged as an inventory finding) |
| AWS.M2.CARDDEMO.TRXFL.VSAM.KSDS | Port | s4.5 | CREASTMT work file (sorted, job-local) |
| AWS.CUSTDATA.CLUSTER | Drop | - | see DEFCUST |
| AWS.M2.CARDDEMO.USRSEC.VSAM.ESDS | Drop | - | see ESDSRRDS |
| AWS.M2.CARDDEMO.USRSEC.VSAM.RRDS | Drop | - | see ESDSRRDS |

| Routine | Disposition | Plan step | Target |
|---|---|---|---|
| COBDATFT | Replace | s4.6 | Java date formatting inside the READACCT job (CBACT01C's only caller) |
| MVSWAIT | Replace | s4.7 | Java sleep inside the `WAITSTEP` step (COBSWAIT's only callee) |

Copybooks (30) are not listed one by one: each becomes the single record-layout definition shared by
the Java code and the golden-set comparer (s2.4, s3.1; prior-work rule §7.3). `UNUSED1Y` has no
`COPY` statement and is not ported.

### 1.6 Explicitly out of scope

| Item | Why |
|---|---|
| `app/app-authorization-ims-db2-mq` (CBPAUP0C, COPAUA0C, COPAUS0C, COPAUS1C, COPAUS2C, DBUNLDGS, PAUDBLOD, PAUDBUNL) | d-scope: optional extension using IMS, DB2 and MQ |
| `app/app-transaction-type-db2` (COBTUPDT, COTRTLIC, COTRTUPC) | d-scope: optional DB2 extension |
| `app/app-vsam-mq` (COACCT01, CODATE01) | d-scope: optional MQ extension |
| CBPAUP0J, MNTTRDB2, TRANEXTR schedule entries | jobs of the extensions above. Their core successors keep their own triggers in the in-app flow: POSTTRAN starts the daily flow without waiting for CBPAUP0J, and the weekly disclosure window (CLOSEFIL → DISCGRP) starts without waiting for MNTTRDB2 |
| Transaction CDV1 / program COCRDSEC | defined in the CSD, no source on `main` |
| 3270 emulation, BMS attribute bytes, CICS pseudo-conversational COMMAREA | replaced by REST + React; the COMMAREA fields a screen needs travel in the session/API |
| z/OS operations: SDSF, IDCAMS, catalogs, JES classes, CA-7 / Control-M definitions | replaced (section 1.4) |
| Enterprise COBOL `TRUNC`, EBCDIC collation, file status `02`, LE `CEEDAYS`, real CICS behavior | not reproducible with GnuCOBOL; logged as "not proven" (prior-work rule §7.8) |
| Cloud deployment, SSO/LDAP, HA, load/performance testing | d-deploy: local Docker Compose and CI only |
| Data from a real mainframe | only `app/data` sample files and fabricated generated sets |

---

## 2. Validation

### 2.1 How parity is proven (d-validation)

| Layer | Method | Reference | Plan step |
|---|---|---|---|
| Batch jobs | **Golden-set diff**: the unmodified COBOL runs under GnuCOBOL 3.1 (`cobc -x -std=ibm -fsign=EBCDIC -I app/cpy`), clock frozen at `2022-07-18` for single-job runs (the chain below moves it per simulated day). The only exceptions are the reference-only compile shims of prior-work rule §7.2 (CBSTM03A `CUSTREC.cpy` tabs and TIOT walk, CBEXPORT/CBIMPORT FD key, a COBOL version of Assembler `COBDATFT` so CBACT01C/READACCT runs, a `CEE3ABD` stub), each kept as a checked-in patch that the harness verifies before it runs; and the Java job runs on the same inputs. Outputs are compared **byte for byte** for text and **field by field** for fixed-width records, using one layout definition shared with the Java code (§7.3). Account and other table after-images are unloaded in key order (s3.4). | COBOL on GnuCOBOL | per job in s4.3–s4.6, harness s4.2 |
| Batch chain | **Multi-day full-chain golden set**: POSTTRAN → INTCALC → COMBTRAN → TRANREPT → CREASTMT (plus TRANBKP and PRTCATBL) over several consecutive business days, with the frozen clock (COBOL and Java alike) set to each simulated day so CBTRN02C's `TRAN-PROC-TS` and the TRANREPT date filter tell the days apart, so balances, TCATBALF and cycle totals carried between days are compared. Each job runs on its own schedule from the inventory: INTCALC (with its COMBTRAN) runs only once, on the last calendar day of the month, never daily. The fixture calendar spans a month-end that falls on a weekend, so that day is never skipped. After each COMBTRAN the harness also reports how many posted transactions are missing from TRANSACT (rows only in older TRANSACT.BKUP generations are not merged back, as on main), so a shared loss is visible rather than passing silently (Q10). Inputs: sample data plus a generated DALYTRAN set covering every reject reason, every disclosure group including the DEFAULT fallback, month-end and leap day. GDG generations are modeled and the harness asserts which generation COMBTRAN consumed (§7.1). Each simulated day runs `referenceRefresh` (TRANTYPE, TRANCATG, TCATBALF reloads from seed) in its scheduled slot with POSTTRAN, so TCATBALF follows the same reset history as production; then POSTTRAN, TRANREPT, then TRANBKP, so TRANREPT reads the day's postings before TRANBKP empties TRANSACT. On the month-end day INTCALC, COMBTRAN and CREASTMT run after that TRANBKP, so COMBTRAN has its same-day backup and statements see the restored transactions; the harness fails a day whose same-day report has no posted rows. TRANREPT runs twice per day: once with the checked-in window (`2022-01-01`–`2022-07-06`, parity with the JCL) and once with both the SORT window and CBTRN03C's DATEPARM set to cover that simulated day (as CORPT00C supplies both for online submissions), so the day's new postings are reported too (§7.5). The second run uses its own scratch generation store, so its backup never becomes the generation COMBTRAN consumes. | COBOL on GnuCOBOL | s6.1 |
| Online | **Automated UI flow tests**: one Playwright suite drives every online transaction through the React UI against the Compose stack: sign-on (admin and user), menus, user admin, account view/update with each validation error, card list/view/update, transaction list/view/add, bill payment, report submission to download, and role boundaries in the UI and API. Expected messages, edit order and field order are read from the COBOL source; each test is named after program + paragraph (L28) and mapped to the s1.3 business-rules files. | COBOL source + s1.3 rules | per screen in s5.x, suite s6.2 |
| Data | **Loader reconciliation**: the loader loads `app/data/ASCII` (L32); record counts and per-field checksums from it against the loaded tables, and a load → unload round trip that reproduces the input bytes. The EBCDIC copies are compared only to report their known differences (ACCTDATA record 49, DISCGRP record 34). `DALYTRAN.PS.INIT`, one all-zero initializer record, is not loaded or round-tripped. `app/data/ASCII` has no USRSEC file, so user rows are reconciled against the local-only DUSRSECJ seed fixture (§1.4 row; user ids, names and types, no clear-text passwords checked in). The round trip also excludes `SEC-USR-PWD`, which is stored as a BCrypt hash and checked by verifying each sample password against its hash. | `app/data` | s3.3, s3.4 |
| Units | Unit tests for the data-type library (money truncation, overpunch, COMP/COMP-3, ids) and services, on PostgreSQL via Testcontainers, never H2 (§7.9). | copybook pictures | s2.4 onward |

Accepted differences are kept to an allow-list that a human reviews:

1. **Masks** (only the three of §7.4 are allowed): wall-clock timestamps on other rows generated by
   the run (report and statement headers, and `TRAN-ORIG-TS`/`TRAN-PROC-TS` on the interest transactions
   CBACT04C writes in `1300-B-WRITE-TX`), keyed by row identity; FILLER padding taken from `app/data`;
   and the processing timestamp the posting job stamps, which §7.4 calls `DALYTRAN-PROC-TS` and CBTRN02C
   writes as `TRAN-PROC-TS` on posted records (`2000-POST-TRANSACTION`). Reject records copy
   `DALYTRAN-PROC-TS` verbatim (`2500-WRITE-REJECT-REC`) and are compared exactly. A frozen clock in
   Java is preferred so the masked fields compare exactly too.
2. **Deliberate deviations** (for example HTML escaping in statements, L26; sequence-based online
   TRAN-IDs, L14; BCrypt passwords, L33) get a checked-in expected output with the deviation id, not a
   mask.
3. **Kept COBOL defects** (L20) are reproduced and logged once a human has decided to keep them:
   Q2, Q3, Q9 and Q10 in section 4, plus any defect found later. Signing off section 4 approves its
   default keep policy for those, and each one gets a residual-risks entry that the s6.3 review checks.

Anything else that differs fails the gate.

### 2.2 Phase 6 gates that count as done

The migration is done when all four phase 6 steps are merged into `migrations/carddemo-java-2` with
CI green:

| Gate | Plan step | Done means |
|---|---|---|
| `g-parity-batch` | s6.1 | The multi-day full-chain golden set passes in CI on every PR; every allow-list entry has a reviewer and a reason; a parity report per job and per day is published. |
| `g-parity-online` | s6.2 | Each of the 17 online programs has passing end-to-end flows mapped to its business rules, including the role-boundary tests; the suite runs in CI and records a video walkthrough. |
| Coverage matrix (s6.3) | s6.3 | `coverage-matrix.md` lists every inventory item with its counterpart, verification method and status, and a CI check fails if an item is missing; `residual-risks.md` lists every deviation, kept defect, drop from section 1 and "not proven" item. |
| `g-handover` | s6.4 | A fresh clone runs end to end from the README alone: build, `docker compose up`, load data, run the nightly chain, sign in and walk the main flows. The handover ties each success criterion in section 3.3 to its evidence. |

Every functional per-step PR before phase 6 also has to show its own golden-set or flow-test output
(ADR 0013); scaffolding PRs show their build and test output. New code names the COBOL program and
paragraph it implements, or carries `@NoCobolSource`.

---

## 3. Value

### 3.1 Manual effort for this scope (estimate)

Bottom-up estimate for a team doing the same plan by hand, in engineer-weeks (ew). These are planning
assumptions for comparison, not measurements; correct them at sign-off if the team's own experience
differs.

| Phase | Work | Manual (ew) |
|---|---|---|
| 1 Discover and scope | inventory, prior-work review, business rules from 20,650 lines, scope | 6 |
| 2 Target architecture | architecture, backend/Compose/CI scaffold, React scaffold, COBOL data-type library | 6 |
| 3 VSAM → PostgreSQL | schema from copybooks, entities, loader with reconciliation, unloader | 6 |
| 4 Batch | framework, GnuCOBOL harness, POSTTRAN, INTCALC, reports and statements, utilities, schedule | 18 |
| 5 Online | 17 programs (14,739 lines; COACTUPC alone 4,236) and 17 screens | 20 |
| 6 Parity and handover | multi-day golden set, Playwright suite, coverage matrix, clean-checkout handover | 8 |
| **Total** | | **64 ew** (about 15 engineer-months; about 4 months for a team of four) |

That is about 320 COBOL lines per engineer-week including tests, parity evidence and documentation.

### 3.2 Devin-assisted effort (expected)

Each of the 28 plan steps is one ticket on the board, worked by a Devin session that opens one PR
with its own test or parity output. Human time goes to decisions, review and sign-off:

| Human activity | Assumption | Human (ew) |
|---|---|---|
| PR review | 28 PRs × about 3 h, plus follow-up rounds | 2.5 |
| Decisions and sign-offs | section 4 questions, `g-scope`, allow-list reviews, phase gates | 1 |
| Parity triage | reviewing reported differences and choosing keep/fix | 1 |
| Handover walkthrough | running the README from a clean checkout, accepting the evidence | 0.5 |
| **Total** | | **about 5 ew** (about 8% of the manual estimate) |

Calendar time is set by the dependency chain (s1 → s2 → s3 → s4 → s6, with s5 in parallel with s4),
not by typing: the expected range is 3–5 weeks. Devin usage (ACUs) is recorded per ticket on the
board; the projection is re-based on the actual phase 1–2 figures before phase 4 starts.

These are expectations. The pilot measures the real numbers: human hours logged against each ticket
and the board's ACU totals.

### 3.3 Success criteria: what earns a "go" on a real workload

The pilot's commitment question is: *would we trust this approach on a production mainframe
workload?* The answer is **go** when all of the following hold at the end of s6.4:

| # | Criterion | Measured by |
|---|---|---|
| S1 | Batch parity: the multi-day full-chain golden set is green with no unexplained difference; the allow-list holds only the three masks, reviewed deviations and decided kept defects. | s6.1 parity report |
| S2 | Online parity: all 17 online programs pass their flow tests, including every validation message and role boundary. | s6.2 suite + video |
| S3 | Completeness: 100% of section 1 items accounted for (ported, replaced or dropped with a logged reason); coverage CI check green. | s6.3 matrix |
| S4 | Repeatability: a fresh clone runs end to end from the README alone. | s6.4 |
| S5 | Traceability: every Java class, job and test names the COBOL program/paragraph it implements, or carries `@NoCobolSource(reason)` if it is infrastructure (ADR 0009). | review + s6.3 matrix |
| S6 | Efficiency: human effort at most 25% of the manual estimate (≤ 16 ew) and calendar time at most 8 weeks. | hours per ticket, board dates |
| S7 | Quality of the per-step gates: no more than 5 fixes in phase 6 for defects that an earlier step's golden set or flow tests should have caught. | phase 6 fix PRs |

Reading the result:

- **Go**: S1–S7 all met. Next is a real workload pilot, with an inventory and scope step like this one.
- **Go with changes**: S1–S4 met but S5, S6 or S7 missed. Fix the process (for example, more edge-case
  inputs earlier or smaller tickets), then repeat on a second slice before a real workload.
- **No go**: any of S1–S4 missed. Parity or completeness could not be shown on a reference app.

---

## 4. Sign-off

Questions that need a human answer before the steps named (the list is frozen at Q1–Q10). Any further COBOL defect found later follows the default policy: keep for parity and log it in residual risks.

| # | Question | Proposed answer | Needed before |
|---|---|---|---|
| Q1 | Port TXT2PDF1 (statement to PDF) or drop it? | Drop; the HTML statement is the readable output | s4.5 |
| Q2 | CBACT04C never rewrites the last account (L20): keep for parity or fix? | Keep, log in residual risks | s4.4 |
| Q3 | CBTRN03C report quirks (L20): keep or fix? | Keep, log in residual risks | s4.5 |
| Q4 | COCRDUPC rejects apostrophes in names (L30): keep, allow `'`, or edit only changed names? | Edit only changed names, log as deviation | s5.3 |
| Q5 | Online TRAN-ID source (L14): sequence or COBOL max+1? | **Decided** in plan step s5.4: database sequence, logged as a deviation | s5.4 |
| Q6 | Oversize online input (L2): reject or truncate like COBOL? | Reject at the API, log as deviation | s5.2 |
| Q7 | KSDS key collation (L12): ASCII or EBCDIC order? | ASCII (`COLLATE "C"`), log as "not proven" | s3.1 |
| Q8 | Are the manual estimate (section 3.1) and the go thresholds S6–S7 acceptable? | as written | s2.1 |
| Q9 | CBTRN02C `1500-B-LOOKUP-ACCT` replaces reject 102 (over limit) with 103 (expired) when both apply: keep for parity or fix? | Keep, log in residual risks | s4.3 |
| Q10 | COMBTRAN merges only the latest TRANSACT.BKUP generation, so transactions backed up on earlier days (or replaced by a later TRANREPT backup, residual risk R5) are not restored at month-end: keep for parity or fix? | Keep, log in residual risks; the harness reports the count | s4.6 |

| Role | Name | Date | Decision |
|---|---|---|---|
| Scope owner | | | |
