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
