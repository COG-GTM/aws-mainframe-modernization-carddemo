# data-loader (plan step s3.3)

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
for s in auth account card transaction batch; do docker compose cp "postgres:/run/secrets/carddemo/$s" "$secrets/"; done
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
| `--replace` | Clears every table and work dataset the run writes, children first, then loads (idempotent). Any run that writes the transaction schema also empties `transaction.transactions`, ASCII included, as TRANFILE's seed does, so posted transactions never outlive the balances they were posted against. |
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
| DALYTRAN.PS | `batch.dalytran_input` | POSTTRAN input: raw 350 bytes plus typed columns, under the job instance `POSTTRAN` / `data-loader:DALYTRAN.PS` that POSTTRAN reads. Non-numeric numeric fields stage as NULL. |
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
