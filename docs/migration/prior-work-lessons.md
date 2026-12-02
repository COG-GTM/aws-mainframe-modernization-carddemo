# Prior modernization work: lessons for `migrations/carddemo-java-2`

Plan step s1.2 (phase *Discover and scope*). **Every later ticket reads this before writing code.**

Decision **d-baseline**: the new build starts fresh from `main`. Nothing below is to be copied from
`migration/carddemo-java`, `migration/ts` or any `devin/*` branch. This file keeps their *lessons*: the
parity traps, defects and review findings they hit, each turned into a rule for the new build.

## 0. What was read

| Source (on `origin/migration/carddemo-java` @ `c251be50` unless stated) | What it gave |
|---|---|
| `docs/migration/residual-risks.md` (UNT149-23) | Kept COBOL defects P1–P5, deviations D1–D8, cross-service consistency C1–C3, security S1–S5, verification limits V1–V5 |
| `docs/migration/coverage-matrix.md` | Program/JCL → Java mapping and verification method per row (31 programs, 38 JCL + 2 PROCs) |
| `docs/migration/validation/batch-service-golden-set.md`, `modernization/verification/README.md` and `notes/{POSTTRAN,INTCALC,TRANREPT,CREASTMT}.md` | Golden-set method, accepted masks, compile shims, "matches COBOL, source defect" items |
| `docs/migration/conventions.md`, `architecture.md` §4.2/§6, `account-view-update.md` §4, `card-service-review.md` | Type rules (money, ids, COMP-3, timestamps) and the per-program differences found |
| 101 commits `main..migration/carddemo-java` (all `bug:` / `fix:` / `Review:` commits read) and the 60 Devin Review threads on PRs #159–#178 | The defects that actually shipped and were fixed |
| `origin/migration/ts` `ts/README.md` (43 commits) | Collation, file-status and codec notes from the TypeScript port |

Shape of that branch, for orientation only: Java 21 / Spring Boot 3.3, five domain services
(auth, customer, account, card, transaction) + `batch-service` + `data-loader`, PostgreSQL 16 with a
schema per service, Spring Batch jobs named after JCL members, a GnuCOBOL golden-set harness, 74
`@CobolFlow` REST flow tests. **No React front end**, no scheduler (CLI/HTTP launch only), PRTCATBL and
TRANBKP never built.

---

## 1. Data representation traps

| # | Trap | What went wrong before | Rule for the new build | COBOL reference |
|---|---|---|---|---|
| L1 | **Money truncates, never rounds** | The first port computed interest with `RoundingMode.HALF_UP`; `1234.56 × 12.00 / 1200` gave 12.35 instead of 12.34 (Devin Review #159, fixed in `conventions.md` §2). | `BigDecimal` scale 2, `RoundingMode.DOWN` for every store into a `V99` field. No `double` anywhere. `grep ROUNDED app/cbl/*.cbl` is empty, so there is no exception. Negative values truncate toward zero. | CBACT04C `1300-COMPUTE-INTEREST` (`COMPUTE WS-MONTHLY-INT = (TRAN-CAT-BAL * DIS-INT-RATE) / 1200`) |
| L2 | **High-order overflow** | COBOL drops high-order digits silently (no `ON SIZE ERROR`). The old branch rejected oversize REST input (D6) but then sized one column too small: the postings ledger was `NUMERIC(11,2)` while `ACCT-CURR-BAL` is `S9(10)V99`, so valid 10-digit postings failed with 500 (`617d5e65`, review #168); bill pay of a balance ≥ 1e9 hit `PostingRequest` limits (review #162). | Size every column and DTO from the copybook picture of the field the value **lands in** (`S9(10)V99` → `NUMERIC(12,2)`, `@Digits(integer=10, fraction=2)`). Decide per field whether to reject (online input) or reproduce truncation (batch parity) and write it down. Known COBOL truncation to keep in mind: COBIL00C moves `ACCT-CURR-BAL S9(10)V99` into `TRAN-AMT S9(09)V99`. | COBIL00C, CVACT01Y, CVTRA05Y |
| L3 | **`PIC 9(n)` ids keep leading zeros** | First port emitted account `00000000001` as JSON `1` (breaking change later, D5). | Store numerically (`BIGINT` + `CHECK` on the picture range, so ORDER BY equals KSDS order) but serialize ids as zero-padded strings. Range-check every id at the API (`merchantId` > 9 digits persisted and later broke serialization and a Flyway `CHECK` migration, review #162). | CVACT01Y `ACCT-ID 9(11)`, CVCUS01Y `CUST-ID 9(09)`, CVTRA05Y `TRAN-MERCHANT-ID 9(09)` |
| L4 | **Zoned overpunch in the ASCII files** | — (handled correctly) | Last byte carries the sign: `{`/`A`–`I` = +0..9, `}`/`J`–`R` = −0..9 (`00000001940{` = +194.00). Test with the first record of `acctdata.txt` and `dailytran.txt`. | all `S9` DISPLAY fields in `app/data/ASCII` |
| L5 | **COMP-3 / COMP edge cases** | `PIC 9(03) COMP` holding `03 E8` (1000) passed `IS NUMERIC` because the check used storage width, not picture digits (review #164, `bdf8628d`). | Packed: 2 digits/byte, sign nibble `C`/`F`/`A`/`E` +, `D`/`B` −, length `ceil((digits+1)/2)`; an unsigned field with a negative sign is invalid. Binary: big-endian, 2/4/8 bytes for 1–4/5–9/10–18 digits, two's complement if signed. **After decoding, reject any value with more digits than the picture.** Packed and binary bytes are never code-page converted. | CVEXPORT (`EXP-ACCT-CURR-BAL S9(10)V99 COMP-3`, `EXP-CUST-ID 9(09) COMP`), CBEXPORT/CBIMPORT |
| L6 | **REDEFINES + code-page conversion** | Converting an export record ASCII↔EBCDIC field-by-field over the primary storage map rewrote the binary fields as text (review #164); the fix then broke same-code-page copies (`99b9a771`). | Code-page conversion must use the storage map of the REDEFINES **view in use**; a same-code-page copy is a byte copy. | CVEXPORT REDEFINES by `EXPORT-REC-TYPE` |
| L7 | **Two timestamp formats** | TRANSACT rows were rendered with one format for all rows: interest rows got DALYTRAN format, a POSTTRAN-posted `System` source row got interest format, an online add with source `System` was exported as interest (reviews #167, #171; `0fec1715`, `11c4462f`, `75fee163`). The table had no provenance, so the fix guessed by record shape (type 01, cat 05, source `System`, desc `Int. for a/c `), which is still wrong for a user row with that shape. | Two formats exist: DB2 `YYYY-MM-DD-HH.MM.SS.NNNNNN` (written by `Z-GET-DB2-FORMAT-TIMESTAMP`) and file `YYYY-MM-DD HH:MM:SS.ffffff` (copied from DALYTRAN). **Store the original 26-byte text of `TRAN-ORIG-TS` and `TRAN-PROC-TS`** in the transaction schema from day one, next to any parsed value. A writer tag is not enough: CBIMPORT copies both fields verbatim from the export record, so an imported row can carry any mix of formats. One row can mix formats. Writers: CBACT04C stamps both fields DB2 format; CBTRN02C copies `DALYTRAN-ORIG-TS` (file format) into `TRAN-ORIG-TS` and stamps `TRAN-PROC-TS` DB2 format; COTRN02C `ADD-TRANSACTION` moves the screen's 10-char dates `TORIGDTI`/`TPROCDTI`, so both fields are `YYYY-MM-DD` + 16 spaces. COBOL clock resolution is hundredths of a second (last four digits `00`). | CBTRN02C `2000-POST-TRANSACTION` / `Z-GET-DB2-FORMAT-TIMESTAMP`, CBACT04C `1300-B-WRITE-TX`, COTRN02C `ADD-TRANSACTION`, CVTRA05Y `TRAN-ORIG-TS`/`TRAN-PROC-TS` |
| L8 | **`PIC X(10)` dates** | — | Map to `DATE` only where COBOL validates/compares it as a date (ACCT open/expiry/reissue, CARD expiry, CUST DOB); keep the rest as text. COBOL compares these as text slices, e.g. CBTRN02C tests `ACCT-EXPIRAION-DATE >= DALYTRAN-ORIG-TS (1:10)`. | COACTUPC `EDIT-DATE-CCYYMMDD`, CBTRN02C `1500-B-LOOKUP-ACCT` |
| L9 | **FILLER is not always spaces** | Golden diffs on FILLER: `app/data` holds zeros/low-values, `RecordWriter` wrote spaces; CBIMPORT outputs hold binary zeros because `INITIALIZE` skips FILLER. | Reproduce what the program leaves in FILLER (low-values for CBIMPORT record areas); only mask FILLER in the golden compare when the COBOL output itself comes from `app/data` padding. | CBIMPORT, CVEXPORT |
| L10 | **Blank vs empty strings** | Space-only list filters returned 400; empty `startTransactionId=` rejected (reviews #172, #173). | A space-filled key/filter means "no filter / start from the top", as in COBOL `SPACES`/`LOW-VALUES` tests. Trim on load; all-blank → null. | COCRDLIC `9500-FILTER-RECORDS`, COTRN00C `STARTBR-TRANSACT-FILE` |

## 2. Ordering and collation

| # | Trap | Rule | COBOL reference |
|---|---|---|---|
| L11 | **Text keys sort in byte order** | Any "read in key order" query (unloads, browse pages, report sorts) on a text key must use `COLLATE "C"`; locale collation reordered exported records and failed the golden set (review #176, `62c99a5f`). Use `COLLATE "C"` on text key columns in the DDL or on every `ORDER BY`. | VSAM KSDS key order |
| L12 | **EBCDIC vs ASCII collation** | On z/OS a KSDS orders by EBCDIC bytes (digits sort *after* letters; lowercase before uppercase). The `migration/ts` port defaulted to EBCDIC order; the Java branch and GnuCOBOL use ASCII. CardDemo keys are numeric or upper-case, so the orders coincide on the sample data, but **mixed letter/digit keys (user ids such as `ADMIN001`, TRAN-IDs with letters) differ**. Pick ASCII (GnuCOBOL-reference) order, state it in the conventions doc, and add one test with a mixed key so a later change is visible. | USRSEC browse in COUSR00C, TRANSACT browse in COTRN00C |
| L13 | **AIX duplicates** | Non-unique AIX (CARDAIX, CXACAIX, TRANSACT AIX on `TRAN-PROC-TS`) → non-unique B-tree index. Duplicate order: after `BLDINDEX` duplicates are in primary-key order, but with `UPGRADE` a record added later is appended to the end of its duplicate group (insertion order). Order duplicates by (AIX key, insertion sequence) with the initial load inserted in primary-key order. Do not sort by primary key alone. GnuCOBOL BDB returns status `00` where Enterprise COBOL returns `02` on a duplicate-key read (the one known golden difference in `migration/ts`). | `CARDFILE.jcl`, `XREFFILE.jcl`, `TRANIDX.jcl` |

## 3. Transaction ids and concurrency

| # | Trap | What went wrong before | Rule |
|---|---|---|---|
| L14 | **Online TRAN-ID allocation** | First port used 16 random base-36 chars; then a DB sequence lifted past the highest numeric id (D1). COBOL takes highest key + 1 (`STARTBR HIGH-VALUES` + `READPREV`), which races under concurrency. A DALYTRAN id loaded later that equals an id already issued makes POSTTRAN fail on the duplicate (COBOL has the same collision). | Use a PostgreSQL sequence, zero-padded to 16, initialized past `max(tran_id)` of numeric ids; never `max()+1` in application code. Document that ids are not gap-free. COTRN02C `ADD-TRANSACTION`, COBIL00C. |
| L15 | **Batch TRAN-IDs are deterministic** | INTCALC builds `PARM-DATE` (10 bytes, `yyyyMMdd00` default) + 6-digit run counter. Rerun with the same PARM collides; an undated run crossing midnight selected the next day's prefix for SYSTRAN and wrote an empty file (review #170, `176627a1`). | Resolve PARM-DATE **once** per job execution and pass it to every step. Refuse a rerun with a PARM whose ids already exist (or make it idempotent). POSTTRAN keeps the DALYTRAN id. CBACT04C `1300-B-WRITE-TX`. |
| L16 | **Idempotent cross-service postings** | Posting called account-service then wrote locally: a retry double-posted. Fixed with a ledger keyed by TRAN-ID, then: concurrent same-id requests returned 500 (both missed the lookup; `617d5e65`), and a `BILL_PAYMENT` reusing a daily id with the same amount/date was silently treated as a replay (review #172, `6d9073db`). | TRAN-ID stays unique across **all** posting types, as TRANSACT's `RECORD KEY IS FD-TRANS-ID` requires: one ledger row per TRAN-ID that records the posting type. A replay succeeds only if account, amount, date **and** type all match. The same id with any difference (for example a `BILL_PAYMENT` reusing a daily id) gets a 409 and no second debit. On a unique/version conflict, roll back and answer from the winner's row. Better: keep posting and TRANSACT write in **one** service/transaction (schema per service still allows the account balance update to be owned by one service called synchronously with an outbox). CBTRN02C `2800-UPDATE-ACCOUNT-REC`, COBIL00C `UPDATE-ACCTDAT-FILE`. |
| L17 | **Two-commit windows** | COBIL00C (C1), POSTTRAN (C2) and COACTUPC account+customer (C3) each span two services; a lost answer leaves the account debited without a TRANSACT row, or the customer updated without the account. No repair job existed. | Design the unit of work per CICS task before splitting services: either co-locate the records a single COBOL `READ UPDATE`/`REWRITE`/`WRITE` sequence touches, or ship an outbox plus a reconciliation query (`account_postings.tran_id` missing from `transactions`) and a repair job. |
| L18 | **`READ … UPDATE` across screens** | Version check only caught races inside one request until DTOs carried `version`. | Every rewritten entity (`Account`, `Customer`, `Card`, `User`) has `@Version`; GET returns it; PUT requires it; conflict → 409 with the COBOL text `Record changed by some one else. Please review`. COACTUPC `9700-CHECK-CHANGE-IN-REC`, COCRDUPC `9300-CHECK-CHANGE-IN-REC`, COUSR02C/03C. |
| L19 | **Paging under concurrent writes** | TRANREPT's offset-paged unload from transaction-service duplicated rows when a lower id was inserted between pages (review #169, `95f1b61d`). | Keyset pagination matching `STARTBR`/`READNEXT`. The cursor comparison and the sort must use the same byte collation: declare text key columns `COLLATE "C"`, or write `WHERE key COLLATE "C" > :last ORDER BY key COLLATE "C"`. Otherwise a locale-ordered `>` skips or repeats rows. |

## 4. Batch job behavior

| # | Trap | Rule | COBOL reference |
|---|---|---|---|
| L20 | **Kept source defects** | Reproduce, and list in the residual-risk log, these behaviors the golden set depends on: CBACT04C never rewrites the **last** account (EOF skips `1050-UPDATE-ACCOUNT`) but still writes its interest rows; CBTRN03C `NEXT SENTENCE` ends the report on an out-of-range record, the last card's account total is never written, the last amount is added twice to the final page total, `S9(09)V99` totals truncate; CBTRN02C runs both checks so reason **103 (expired) overwrites 102 (over limit)** (first port returned 102, review #159). Each needs a human "keep or fix" decision recorded once. | CBACT04C main loop, CBTRN03C, CBTRN02C `1500-B-LOOKUP-ACCT` |
| L21 | **Abend, don't skip** | First port silently skipped a TCATBAL row with no account and used 0% when DEFAULT rate was missing (review #159). COBOL abends (`9999-ABEND-PROGRAM` / `CEE3ABD`). Unexpected file status → failed step, non-zero RC; never a skipped record. | CBACT04C `1100-GET-ACCT-DATA`, `1110-GET-XREF-DATA`, `1200-A-GET-DEFAULT-INT-RATE` |
| L22 | **Interest charges again on rerun** | CBACT04C opens TCATBAL input-only, so a second run (new PARM) charges the same balances again; smoke scripts did exactly that (reviews #159, #160). Once-per-period is enforced by the scheduler (d-scheduler), and smoke tests must not run financial jobs by default. | CBACT04C |
| L23 | **Bound input means only that input** | `--dd=DALYTRAN` posted every pending staged row, not just the file's records; reject records copied the wrong file record when ids matched another pending row; nonblank FILLER in rejects was lost; a repeated id in a comma list crashed `Set.of` after posting (review #167). | A job run processes exactly the records of its input DD, in file order; DALYREJS carries the **original 350 input bytes** + 80-byte reason. Validate all CLI/DD arguments (format × code page combinations, e.g. EBCDIC line-sequential is invalid) **before** any posting step. | CBTRN02C `2500-WRITE-REJECT-REC` |
| L24 | **Output format follows the file, not the name** | INTCALC with `--format=line` produced a SYSTRAN generation that COMBTRAN then read as fixed-width (`.txt` suffix sniffing). | Each DD carries an explicit record format (fixed LRECL / line / variable with RDW); generations keep it. VBRCFILE: z/OS RDW length includes the 4 bytes; GnuCOBOL writes a different prefix, so convert before comparing. | CBACT01C VBRCFILE, COMBTRAN |
| L25 | **COND / RC and table overflows** | Map JCL `COND` and RETURN-CODE per step. CBSTM03A tables `OCCURS 10` transactions per card / 51 cards overflow silently in COBOL; Java abends RC 16 instead (deliberate). | CBSTM03A, JCL `COND=` |
| L26 | **Statements need escaping without breaking records** | CBSTM03A copies names/addresses raw into HTMLFILE (script injection, review #171). Escaping `& < >` can push a line past 100 bytes and lose the closing tag (`a80e8c7c`). Shorten by whole characters so the tag stays. | CBSTM03A HTMLFILE (LRECL 100) |
| L27 | **Data-loader reset** | `--replace` that resets staging but keeps posted transactions replays the whole batch (review #165). Reset clears every table a job writes; validate output paths before loading. | IDCAMS/REPRO JCL (ACCTFILE, TRANFILE, …) |

## 5. Online program behavior

| # | Trap | Rule | COBOL reference |
|---|---|---|---|
| L28 | **Messages and edit order come from source** | Messages, edit order and field order are read from the COBOL; there is no CICS region to run (V1). Name each test after program + paragraph (e.g. `COTRN02C_VALIDATE_INPUT_KEY_FIELDS_*`) and generate the coverage table from the test names so CI can flag staleness. | all 17 CICS programs |
| L29 | **Don't invent rules** | First account PUT added three rules COBOL lacks (expiry ≥ open, reissue ≥ open, cash ≤ credit), rejected negative limits, accepted `y`/`n`, and could not edit balance/cycle fields that COACTUPC unprotects (`account-view-update.md` §4). | COACTUPC `1200-EDIT-MAP-INPUTS`, `3320-UNPROTECT-FEW-ATTRS`, `FLG-YES-NO-ISVALID` |
| L30 | **Quirks that change accepted input** | `1260-EDIT-US-PHONE-NUM` tests the area code twice and never the line number (reproduced); phone parsing must still reject malformed delimiters rather than silently reformat (review #174). COCRDUPC `1230-EDIT-NAME` rejects apostrophes, so sample card `7026637615032277` (`Lucious O'Connell`) cannot be updated unchanged (P3, **decision needed**); apply the edit only to a changed name? Record the decision before building card update. | COACTUPC `1260-EDIT-US-PHONE-NUM`, COCRDUPC `1230-EDIT-NAME` |
| L31 | **COBOL defects not to reproduce** | COACTUPC `ACCT-UPDATE-RECORD` lacks `ACCT-ADDR-ZIP`, so REWRITE writes group id into the zip bytes; COCRDUPC REWRITE moves the typed account and an unset CVV. Both were reported, not reproduced (P5). | COACTUPC `9600-WRITE-PROCESSING`, COCRDUPC `9200-WRITE-PROCESSING` |
| L32 | **Sample data fails edits** | Sample customer 1 fails three COACTUPC edits as stored (P4); ACCTDATA record 49 ZIP and DISCGRP record 34 rate differ between ASCII and EBCDIC copies; `ACCT-GROUP-ID` is blank so DISCGRP falls back to `DEFAULT`; `DALYTRAN.PS.INIT` is one all-zero record, not data. Load `app/data/ASCII` and say so. | `app/data` |
| L33 | **Sign-on and passwords** | COSGN00C upper-cases user id and password. A name edit with a lower-case variant of an upper-case password re-hashed the password (review #175, `c58b662b`). Hash with BCrypt; only re-hash when the password field actually changes. | COSGN00C `PROCESS-ENTER-KEY`, COUSR02C `UPDATE-USER-INFO` |
| L34 | **CSUTLDTC** | LE `CEEDAYS` is not available; date-validation codes/messages are a hypothesis (V2). An 8-char input crashed the substring logic (review #171). One shared implementation, called by COTRN02C, CORPT00C and CSUTLDPY ports (the old branch had three). | CSUTLDTC, CSUTLDPY |

## 6. Security and operations findings to design in up front

| # | Finding (old branch) | Rule |
|---|---|---|
| L35 | All endpoints open, no role check (review #159); later stateless 8-h tokens with no revocation, so demoted admins kept access (#166). | Token auth from the first service ticket; role (`SEC-USR-TYPE` A/U) re-checked against the user store on admin operations. |
| L36 | Default token secret in Compose allowed forging admin tokens (#166); seeded `Password1`/`PASSWORD` users (#159). | No secret defaults that work outside local Compose; fail start-up without one in non-local profiles. Sample users only via data-loader with a documented local-only flag. |
| L37 | Service-to-service forwarder minted a `BATCH` identity for any call with no caller (#166). | Only a `--job=` process may mint the batch identity. |
| L38 | Batch CLI and `/api/v1/batch/**` need no admin role (S1, #167, #169). | Batch launch over HTTP requires role A; CLI relies on host access, documented. |
| L39 | Ports bound on all interfaces; `carddemo`/`carddemo` DB creds (#159). | Compose binds `127.0.0.1`; creds from env. |
| L40 | Test leaks: `@ComponentScan` picked up test stubs; a test `application.yml` replaced (not overlaid) the main one (S5). | Profile-specific test config only (`application-test.yml`); no broad component scans across packages. |
| L41 | CLI job start marked live web-submitted reports `FAILED` (#175). | Recovery of interrupted async work keys on the owning instance, not "everything running". |

## 7. Verification lessons (d-validation: golden-set batch diff + UI flow tests)

1. **Include TRANBKP in the chain and model the GDG.** COMBTRAN reads `TRANSACT.BKUP(0)`, the newest generation, whoever wrote it. TRANBKP (scheduled separately in `app/scheduler/CardDemo.controlm`) and TRANREPT's unload step (`TRANREPT.jcl` / `TRANREPT.prc`) both write `TRANSACT.BKUP(+1)`, so after a report COMBTRAN reads the report's snapshot. Model generations as an ordered list and have the harness assert which generation COMBTRAN consumed. The old harness fed COMBTRAN fresh postings in place of that backup, so it could pass while dropping transactions from earlier runs. Seed TRANSACT with prior rows, run TRANBKP, and check that COMBTRAN output keeps them.
1. **Reference = unmodified COBOL under GnuCOBOL 3.1**, `cobc -x -std=ibm -fsign=EBCDIC -I app/cpy`,
   VSAM loaded into GnuCOBOL indexed files from `app/data/ASCII`, clock frozen with
   `COB_CURRENT_DATE='2022/07/18 00:00:00.00'` (or `faketime`), Control-M order
   POSTTRAN → INTCALC (PARM `2022071800`) → COMBTRAN → TRANREPT → CREASTMT.
2. **Compile shims are reference-only and checked**: CBSTM03A's tab-indented `CUSTREC.cpy` and its
   TIOT walk (z/OS control blocks); CBEXPORT/CBIMPORT FD key at offset 27; Assembler `COBDATFT` re-expressed
   in COBOL for CBACT01C; `CEE3ABD` stub. Keep each shim as a checked-in patch against the unmodified source and fail the run if the applied diff differs from that recorded patch (the CBEXPORT/CBIMPORT key rewrite is a real field change, so a "whitespace only" guard is wrong).
3. **Compare bytes, not lines.** `splitlines()` hid a trailing-newline/line-ending change (review #176).
   Compare text outputs byte for byte, fixed-width records field by field from **one** layout definition
   shared by Java and the comparer.
4. **Only three masks were justified**: wall-clock timestamps (compared by format, digits masked). Mask by **row identity**, not by output file: the masked set is the TRAN-IDs posted from this run's DALYTRAN (`TRAN-PROC-TS` only) and generated in this run's SYSTRAN (both timestamps). These rows keep that mask wherever they appear later (TRANSACT, a TRANBKP or TRANREPT backup, COMBTRAN output). Seeded rows and COTRN02C entries must compare exactly. Better: inject the frozen `2022-07-18` clock into Java too so these compare exactly. The other two masks:
   FILLER sourced from `app/data` padding, and `DALYTRAN-PROC-TS` stamped by the posting job. Every other
   difference fails the gate. Account after-images come from a table unload in key order (L11).
5. **Mind the report window.** TRANREPT's SORT `INCLUDE` keeps `TRAN-PROC-DT` between the JCL symbols `PARM-START-DATE` `2022-01-01` and `PARM-END-DATE` `2022-07-06`. Rows stamped by a frozen `2022-07-18` clock fall outside that window, so a report golden set that uses the checked-in dates never sees this run's postings. Run TRANREPT once with the checked-in window (parity) and once with a window covering the frozen date. Pass the window as a job parameter.
6. **Deliberate deviations get a reviewed expected diff, not a mask.** L26 HTML escaping cannot match CBSTM03A's raw bytes on an `&`/`<` fixture. Check in the expected Java output for that fixture with the deviation id, and compare it byte for byte. The plain sample set, which has no specials, must still match the COBOL reference exactly.
7. **Edge sets beat sample data**: sample accounts have zero `ACCT-CURR-CYC-DEBIT` (hits CBACT01C's
   `2525.00` default only), no HTML specials, no mixed-case keys, no 10-digit balances. Add edge inputs for
   each trap above (L2, L5, L7, L12, L20, L23, L26).
8. **Not proven by GnuCOBOL**: Enterprise COBOL `TRUNC` options, EBCDIC collation, file status `02` on
   duplicates, LE `CEEDAYS`, CICS behavior. Keep these in the residual-risk log, not in the "verified" column.
9. **Tests on PostgreSQL via Testcontainers, never H2** (the first port's H2 tests never exercised the
   Flyway SQL or `NUMERIC`/`CHECK`). Pin Testcontainers ≥ 1.21 (Docker Engine 29 rejects 1.19's API version).
10. CI needs `JAVA_HOME=/usr/lib/jvm/java-21-openjdk-amd64`; the Docker build may need
   `MAVEN_MIRROR_URL=https://maven-central.storage-download.googleapis.com/maven2/`; host port 8084 can be taken
   on dev VMs (publish transaction-service elsewhere).

## 8. Gaps the old branch left (scope for this build)

- **No React UI** (d-ui-style needs the 17 screens with a modern look) and therefore no UI flow tests.
- **No in-app scheduler**: jobs launched only by CLI/HTTP (d-scheduler needs Spring Batch flow + cron + CLI).
- **PRTCATBL and TRANBKP** never built; COMBTRAN took `TRANSACT.BKUP(0)` from a `--dd` argument.
- CBTRN01C only checked by SYSOUT test, not in the golden chain; CBEXPORT/CBIMPORT/READ* outside the chain.
- EBCDIC golden sets never compared (all ASCII).
- No repair job for the cross-service windows (L17).

## 9. Decisions to carry forward (need a human answer once)

| Item | Options | Old branch chose |
|---|---|---|
| CBACT04C last-account defect (L20) | keep for parity / fix (ACCTFILE then differs from golden) | keep |
| CBTRN03C report quirks (L20) | keep / fix | keep |
| COCRDUPC apostrophe rule (L30) | keep / allow `'` / edit only changed names | keep |
| Online TRAN-ID source (L14) | sequence / COBOL max+1 | sequence |
| Overflow on online input (L2) | reject / truncate like COBOL | reject |
| KSDS collation (L12) | ASCII (GnuCOBOL) / EBCDIC (z/OS) | ASCII (implicit) |
