# verification: GnuCOBOL golden-set harness (s4.2, `g-harness`)

ADR-0013. Each batch program runs twice on the same input and every output dataset is compared:

1. **Reference**: the unmodified program from `app/cbl`, compiled with
   `cobc -x -std=ibm -fsign=EBCDIC -I app/cpy` plus the reference-only shims in `src/test/cobol`:
   `COBDATFT.cbl` (for `app/asm/COBDATFT.asm`, called by CBACT01C), `MVSWAIT.c` (for `app/asm/MVSWAIT.asm`, called by
   COBSWAIT) and `CEE3ABD.c` (LE abend: message, condition code 16). Its KSDS inputs are GnuCOBOL indexed files
   loaded from `app/data/ASCII`. The clock is frozen with `COB_CURRENT_DATE='2022/07/18 00:00:00.00'`, and
   `COB_LS_FIXED=TRUE` keeps trailing spaces in line-sequential output. After the run, each KSDS is unloaded in
   key order.
2. **Java**: `data-loader --source=ASCII --replace` (s3.3 load), then `data-loader --unload` (s3.4), which is the job's
   KSDS input. Then `java -jar batch-service.jar --job=<JCL member> --dd=...`, and finally the s3.4 unload of the
   KSDS state. TRANSACT has no sample file, so `--unload-outputs` writes it in the form GnuCOBOL writes.
   Jobs that call services (INTCALC calls account-service's `/internal/v1/interest-cycles`) first start
   `auth-service.jar` with a generated signing key and batch client secret, then pass the JWKS URI to the services and
   `CARDDEMO_INTERNALAUTH_TOKENURI` / `CARDDEMO_INTERNALAUTH_CLIENTSECRET` to the batch run (ADR-0008 / architecture §10);
   without them the first internal call fails.
3. **Compare**: `data-loader --golden=src/test/resources/golden/<JOB>.tsv --reference=... --actual=...`
   (`GoldenSetCheck`). It compares bytes first, then decodes the records with the layout read from the COBOL
   source, so a failure names the record, field, byte range and (for numbers) both values. The only masks come
   from `ReviewedException.all()` (`data-loader/.../reviewed-byte-exceptions.tsv`). To accept a difference on
   purpose, add a row there with its decision and reason. `VB` outputs differ only in framing: GnuCOBOL prefixes each
   record with a 2-byte data length and 2 NULs, while the Java jobs write a z/OS RDW (L24) whose length includes
   the 4-byte descriptor. The check is not looser: record counts must agree and every record's data must match byte
   for byte, so only the descriptor length bytes (n vs n+4) may differ.

```bash
cd modernization
JAVA_HOME=/usr/lib/jvm/java-21-openjdk-amd64 mvn -B install -DskipTests -pl verification -am
JAVA_HOME=/usr/lib/jvm/java-21-openjdk-amd64 mvn -B -pl verification verify -Dgolden.required=true
cat verification/target/golden/READACCT.txt
JAVA_HOME=/usr/lib/jvm/java-21-openjdk-amd64 verification/mutation-check.sh   # one cent off must turn it red
```

When `cobc` is missing, `GoldenSetIT` is skipped, so plain `mvn verify` still runs without GnuCOBOL. The CI job
`golden-set` sets `golden.required`, so there a missing compiler fails the build. Work files and reports go to
`target/golden/<JOB>/` (they hold the sample data, so they stay out of git).

## Multi-day NIGHTLY chain (s6.1, `g-parity-batch`)

`NightlyChainGoldenSetIT` runs the s4.7 NIGHTLY chain on both sides over four consecutive business days
(2024-02-27, 02-28, 02-29 = leap day and February's month-end business day, so INTCALC and CREASTMT run, and 03-01).
The GnuCOBOL side keeps one set of KSDSs (ACCTDATA, TCATBALF, TRANSACT) across jobs and days and re-does each JCL step
(TRANBKP REPRO + DELETE/DEFINE, CBTRN02C, CBACT04C with `PARM=<cycle date>00`, COMBTRAN SORT + REPRO, CBSTM03A,
CBTRN03C). The Java side runs one `batch-service.jar --job=NIGHTLY --param=CYCLE-DATE=<day>
--param=DALYTRAN-INSTANCE=<staging>` per day against the same tables. Each job's outputs and the state it hands on
(`golden/nightly/<JOB>.tsv`), and the KSDS state after the day (`END-OF-DAY.tsv`), are compared per day.

Inputs come from `NightlyChainFixtures`: the sample data with ACCT-GROUP-IDs A000000000, ZEROAPR, an unknown group
and blank (both DEFAULT), and a generated DALYTRAN per day with every CBTRN02C reject reason (100-103) and a leap-day
account that posts on 02-29 and expires on 03-01. Only the fabricated sample data is used. The report is
`target/golden/NIGHTLY-CHAIN.txt` (a job x day table, every check, the allow-list), and CI writes its table to the job
summary. Every field the check masks must be a reviewed row of `golden/nightly/allow-list.tsv`, and the test fails on
an unused row.

## Adding a batch port

Each port proves parity here. Add a `GoldenJob` to `GoldenSetIT` with the COBOL sources (main program first, then
shims), the KSDS it reads or updates, its sequential output DDs and any Java arguments (`--parm`, `--param`).
Then add `src/test/resources/golden/<JOB>.tsv` with one row per output dataset: name, file, RECFM `FB`/`LS`/`VB`,
LRECL, the COBOL source holding its layout, and its 01 record(s). Pilot: `READACCT` (CBACT01C), 5 datasets.

A job that reads a sequential input DD (RECFM=F) lists it as a `SeqInput` (its app/data/ASCII source is padded to
LRECL for both sides); a KSDS it writes or updates (OPEN OUTPUT / I-O) is named in `updated`, bound to the Java job
as a copy of its unload and compared after the run, and must appear in the spec; a KSDS it only reads may be left out
of the spec, because the harness proves the Java job left it unchanged. `returnCode` is the RC both sides must end
with. `POSTTRAN` (CBTRN02C) runs on the samples, on `POSTTRAN-REJECTS` (every reject code 100-103, including 103
overwriting 102, and a TCATBALF record created before any is read) and on `POSTTRAN-OVERFLOW` (high-order truncation
of ACCT-CURR-BAL and TRAN-CAT-BAL). CBTRN01C writes only SYSOUT: its DISPLAY lines are compared with the Java job's
`SYSOUT` DD line for line, on the samples and on the reject-path edits.

A `GoldenJob` can also carry `Extras` (reports and statements, s4.5): `includes` (copybook overrides searched before
`app/cpy`, e.g. `src/test/cobol/cpy` for CREASTMT), `patches` (`SourcePatch`: a line range of a copied reference
source is commented out, each end checked against its expected text, with the reason) and `fixtures` (`Fixture`:
an input generated by `ReportFixtures`, written byte for byte under `target/golden/<JOB>/fixtures/` in the framing
its program reads (TRANREPT's `TRANFILE` and `DATEPARM` are fixed-width records without line separators), and bound
to the reference, the Java job (`--dd=<DD>=<file>`) or both; with a key length the reference gets a GnuCOBOL indexed
file loaded from it). These inputs come on top of
the `data-loader` load in step 2, so reproducing TRANREPT, CREASTMT or PRTCATBL by hand needs them too; the
`GoldenSetIT` job definitions list them.
