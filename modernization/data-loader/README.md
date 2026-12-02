# data-loader (plan steps s3.3 and s3.4)

Loads the sample datasets of `app/data` into the service schemas over JDBC and prints a reconciliation report
(`g-load`). It replaces the IDCAMS REPRO steps of ACCTFILE, CARDFILE, CUSTFILE, XREFFILE, TCATBALF, DISCGRP,
TRANTYPE, TRANCATG, TRANFILE and DUSRSECJ. Records are decoded with the carddemo-common `RecordCodec`
(`FixedLengthFile` for `app/data/EBCDIC`, `LineSequentialFile` for `app/data/ASCII`) and converted with the rules of
`docs/migration/copybook-to-schema.md`.

```bash
cd modernization
JAVA_HOME=/usr/lib/jvm/java-21-openjdk-amd64 mvn -B -pl data-loader -am package -DskipTests
# against the compose stack (services must have run their Flyway migrations first). Copy only the five service
# passwords, outside the checkout, and delete them afterwards (or export AUTH_DB_PASSWORD=... etc. instead):
secrets=$(mktemp -d)
for s in auth account card transaction batch; do
  mkdir "$secrets/$s" && docker compose cp "postgres:/run/secrets/carddemo/$s/spring.datasource.password" "$secrets/$s/"
done
# Java 21 (the jar targets it); the URL follows the compose port mapping.
export CARDDEMO_DB_URL="jdbc:postgresql://localhost:${POSTGRES_PORT:-5432}/carddemo"
/usr/lib/jvm/java-21-openjdk-amd64/bin/java -jar data-loader/target/data-loader.jar --source=EBCDIC --replace --sample-users --secrets-dir="$secrets"
/usr/lib/jvm/java-21-openjdk-amd64/bin/java -jar data-loader/target/data-loader.jar --source=ASCII --replace --secrets-dir="$secrets"
rm -rf "$secrets"
```

| Option | Meaning |
|---|---|
| `--source=EBCDIC\|ASCII` | Copy of the data to load (default `EBCDIC`, the complete set). |
| `--data-dir=PATH` | `app/data` (default: searched upward from the working directory). |
| `--jdbc-url=URL` | Default `$CARDDEMO_DB_URL` or `jdbc:postgresql://localhost:5432/carddemo`. |
| `--secrets-dir=PATH` | Reads `<PATH>/<service>/spring.datasource.password`; otherwise `<SERVICE>_DB_PASSWORD`. |
| `--replace` | Clears every table and work dataset the run writes, children first, then loads (idempotent). Any run that writes the transaction schema also empties `transaction.transactions`, ASCII included, as TRANFILE's seed does, so posted transactions never outlive the balances they were posted against. Any run that loads ACCTDATA also empties `account.interest_cycles` (CBACT04C cycles applied by INTCALC), so a reload lets the same PARM month charge interest again. |
| `--unload=DIR` | Unloads instead (s3.4, see below): writes each dataset back to `DIR/<EBCDIC\|ASCII>/<source file name>` and compares it with the source. |
| `--sample-users` | Also loads USRSEC into `auth.users` (local only: the demo users have well-known passwords). EBCDIC only: USRSEC has no ASCII copy. |

Each schema is written as its own role `carddemo_<service>` (override with `<SERVICE>_DB_USER`), so the loader needs no
cross-schema grants. Exit codes: 0 loaded and reconciled, 8 reconciliation mismatch, 12 load stopped (stderr says
whether nothing was committed or data may be committed, after a commit, a failed commit whose outcome is unknown, or a
failed reconciliation read, in which case rerun with `--replace`), 16 usage error.

## What goes where

| Dataset | Target | Notes |
|---|---|---|
| ACCTDATA | `account.accounts` | ACCDATA.PS is a byte-identical copy: decoded and reconciled against the same table. |
| CUSTDATA | `account.customers` | |
| CARDXREF | `account.card_xref` | |
| CARDDATA | `card.cards` | `CARD-CVV-CD` is discarded (d-cvv-storage = drop-cvv). |
| TRANTYPE, TRANCATG, DISCGRP, TCATBALF | `transaction.*` | |
| DALYTRAN.PS.INIT | `transaction.transactions` | TRANFILE's seed: LOW-VALUES in every field but FILLER (L32), so the table starts empty. |
| USRSEC | `auth.users` | Password upper-cased and BCrypt-hashed (cost 12), `password_case_folded = true`; clear text is never stored. |
| DALYTRAN.PS | `batch.dalytran_input` | POSTTRAN input: raw 350 bytes plus typed columns, each staging under its own job instance (`POSTTRAN` / `data-loader:DALYTRAN:<id>`), recorded in `batch.dalytran_staging` with its load time and code page. `--dataset=DALYTRAN.PS` without `--replace` stages another business day next to the earlier ones; POSTTRAN posts the latest one it has not completed (or `--param=DALYTRAN-INSTANCE=<id>`); `--replace` clears every staging. Non-numeric numeric fields stage as NULL. |
| EXPORT.DATA.PS | `batch.work_dataset_record` | CBEXPORT output kept as raw records in work dataset `EXPORT.DATA`; `EXP-CARD-CVV-CD` is zeroed. |

## Load and reconciliation

1. Every file is decoded (strict) and converted before anything is written. A record that fails stops the load with
   the dataset and record number, e.g. `AWS.M2.CARDDEMO.ACCTDATA.PS record 3: ACCOUNT-RECORD.ACCT-ID at offset 0: ...`.
   A non-blank invalid date (rule D, d-card-expiry-date = date-reject) names the key and field. A duplicate key stops
   the load (VSAM status 22).
2. Each schema is written in its own transaction; all are committed only after every write succeeded. Without
   `--replace` a non-empty target stops the load.
3. Rows are read back with SQL and compared with the source file: record count, key set, and control totals (every
   money column: balances, credit limits, cycle totals, category balances, interest rates; DALYTRAN and export
   transaction amounts). Raw work datasets are also compared byte for byte (SHA-256).

## Unload and g-roundtrip

`--unload=DIR` is the reverse of the load (s3.4, the IDCAMS REPRO KSDS-to-sequential of TRANBKP STEP05R): every
dataset the same options would load is written back in its copybook's layout, EBCDIC fixed-length or ASCII line
sequential, read as the same per-schema roles.

```bash
secrets=$(mktemp -d)
for s in auth account card transaction batch; do
  mkdir "$secrets/$s" && docker compose cp "postgres:/run/secrets/carddemo/$s/spring.datasource.password" "$secrets/$s/"
done
out=$(mktemp -d)   # the files hold the sample PII: owner-only, outside the checkout, never app/data
# a dataset unloads in the --source it was loaded from, so each unload follows its own load;
# --replace clears the tables (posted transactions too): run this against a local sample database only
java -jar data-loader/target/data-loader.jar --source=EBCDIC --replace --sample-users --secrets-dir="$secrets"
java -jar data-loader/target/data-loader.jar --source=EBCDIC --sample-users --secrets-dir="$secrets" --unload="$out"
java -jar data-loader/target/data-loader.jar --source=ASCII --replace --secrets-dir="$secrets"
java -jar data-loader/target/data-loader.jar --source=ASCII --secrets-dir="$secrets" --unload="$out"
rm -rf "$secrets"
```

- Table rows are written in key order (the key fields' bytes in the output code page, as the KSDS orders them) through the shared
  `RecordCodec`; ACCDATA from `account.accounts`; DALYTRAN.PS.INIT as its LOW-VALUES placeholder while
  `transaction.transactions` is empty, its rows once it is not; DALYTRAN.PS from the staged POSTTRAN input and
  EXPORT.DATA from the work dataset, both raw, in record order.
- What a column cannot give back (blank, zero or LOW-VALUES loaded as NULL or 0, FILLER, a negative zero, ASCII line
  length and CR LF / LF) comes from the forms the loader recorded in `<schema>.load_source_form`
  (`docs/migration/copybook-to-schema.md` §3).
- A dataset unloads only in the `--source` it was loaded from (its raw records and FILLER bytes are in that code
  page), and only once loaded by this version (it has source forms); otherwise the unload stops and says why.
  Files are written owner-only and renamed into place.
- Each file is then compared with the source byte for byte (`g-roundtrip`). Only the fields of
  [`reviewed-byte-exceptions.tsv`](src/main/resources/com/carddemo/dataloader/reviewed-byte-exceptions.tsv) may
  differ, and only by holding their unloaded value; the s4.2 golden-set harness adds the same list
  (`ReviewedException.all()`) to its own golden-set masks (prior-work-lessons §7.4):

| Dataset | Field | Unloads as | Why |
|---|---|---|---|
| CARDDATA | `CARD-CVV-CD` | `000` | d-cvv-storage = drop-cvv: the CVV is not stored |
| EXPORT.DATA | `EXP-CARD-CVV-CD` | `000` (COMP zero) | d-cvv-storage = drop-cvv: zeroed on load |
| USRSEC | `SEC-USR-PWD` | spaces | Only the BCrypt hash is stored (rule P, ADR-0008) |

Output, the sample data (`DataUnloaderIT`, run by CI's `mvn -B verify` for both code pages):

```text
g-roundtrip OK: 13 datasets, every byte identical outside the reviewed exceptions [CARD-CVV-CD, EXP-CARD-CVV-CD, SEC-USR-PWD]
g-roundtrip OK: 9 datasets, every byte identical outside the reviewed exceptions [CARD-CVV-CD]
```

Exit codes: 0 every file round-trips, 8 a byte differs outside the reviewed exceptions (the report names the record,
byte and field, never the data), 12 unload stopped, 16 usage error.

## Batch outputs and the golden set (s4.2)

```bash
# TRANSACT has no sample file: write it as GnuCOBOL does (ASCII line sequential, 350-byte TRAN-RECORD lines, key order)
java -jar data-loader/target/data-loader.jar --source=ASCII --secrets-dir="$secrets" --unload="$out" --unload-outputs
# g-harness: compare GnuCOBOL and Java batch outputs (see verification/README.md)
java -jar data-loader/target/data-loader.jar --golden=verification/src/test/resources/golden/READACCT.tsv \
    --reference="$ref" --actual="$java"
```

`--golden` first compares each dataset in the spec byte for byte. Then it decodes both sides with the layout read
from the COBOL source and names every field that differs, for example `record 3: field
OUT-ACCT-REC.OUT-ACCT-CURR-BAL (bytes 13-24) expected 147.00, Java 147.01`. Numbers are shown, text never.
`reviewed-byte-exceptions.tsv` is its only mask, as it is for g-roundtrip. Exit codes: 0 `g-harness OK`,
8 a difference, 12 the check could not run.
