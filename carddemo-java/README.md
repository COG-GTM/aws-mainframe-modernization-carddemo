# CardDemo - Java / Spring Boot

Spring Boot 3 (Java 17, Maven) migration of the CardDemo CICS/VSAM/JCL application in `app/`.

## Build and test

```bash
cd carddemo-java
mvn -B verify          # JDK 17+, compiles and runs the unit/integration tests (H2)
```

## Run (H2, development)

```bash
cd carddemo-java
export CARDDEMO_SEED_ADMIN_PASSWORD=<pick one>   # password for ADMIN001..ADMIN005
export CARDDEMO_SEED_USER_PASSWORD=<pick one>    # password for USER0001..USER0005
mvn spring-boot:run                              # or: java -jar target/carddemo-java-1.0.0-SNAPSHOT.jar
```

Run it from `carddemo-java/`: on first start it loads the VSAM sample data from `../app/data/ASCII`
into empty tables, and the users from `../app/data/EBCDIC/AWS.M2.CARDDEMO.USRSEC.PS` into an empty user
table. The legacy clear-text passwords in the unload are not used: users are only seeded when both
variables are set (otherwise set them and restart). The H2 SQL console has no application login, so it
is off by default; on a trusted machine add `--spring.h2.console.enabled=true` and open
`http://localhost:8080/h2-console` (JDBC URL `jdbc:h2:mem:carddemo`).

## Run (PostgreSQL, production)

```bash
export CARDDEMO_DB_URL=jdbc:postgresql://db:5432/carddemo CARDDEMO_DB_USER=carddemo CARDDEMO_DB_PASSWORD=...
java -jar target/carddemo-java-1.0.0-SNAPSHOT.jar --spring.profiles.active=postgres
```

Set `carddemo.seed.enabled=false` after the first load, or point `carddemo.seed.location` at a different data set.
HTTP Basic sends credentials with every request: serve the API over HTTPS only (TLS at the load balancer /
ingress, or `server.ssl.*`).

## Sample data (VSAM -> relational)

| Property | Meaning |
|---|---|
| `carddemo.seed.format=ascii` | fixed-width text extracts (`app/data/ASCII`, default) |
| `carddemo.seed.format=ebcdic` + `carddemo.seed.location=file:../app/data/EBCDIC/` | raw EBCDIC VSAM unloads |

EBCDIC files are decoded as code page IBM-037 and split into fixed-length records (LRECL from the
copybook). IBM-037 maps zoned-decimal sign nibbles to the same overpunch characters (`{`, `A`-`I`,
`}`, `J`-`R`) as the ASCII extracts, so one parser handles both formats. No CardDemo VSAM layout uses
COMP-3; packed fields would need nibble decoding before parsing.

| Copybook | VSAM file | Entity / table |
|---|---|---|
| CSUSR01Y | USRSEC | `UserSecurity` / `user_security` (BCrypt password) |
| CVACT01Y | ACCTDAT | `Account` / `account` |
| CVACT02Y | CARDDAT (+CARDAIX) | `Card` / `card` |
| CVACT03Y | CCXREF (+CXACAIX) | `CardXref` / `card_xref` |
| CVCUS01Y | CUSTDAT | `Customer` / `customer` |
| CVTRA05Y | TRANSACT | `Transaction` / `transactions` |
| CVTRA01Y / 02Y / 03Y / 04Y | TCATBALF / DISCGRP / TRANTYPE / TRANCATG | `TranCatBalance`, `DisclosureGroup`, `TransactionType`, `TransactionCategory` |

Signed `PIC S9(n)V99` amounts are `BigDecimal` columns with the same precision and scale.

## REST API (HTTP Basic, user types A = ADMIN, U = USER)

| Legacy program | Endpoint |
|---|---|
| COSGN00C signon | `POST /api/auth/signon` `{"userId","password"}` (no auth) |
| COMEN01C / COADM01C menus | `GET /api/menu` - options with the endpoint for each program |
| COACTVWC / COACTUPC | `GET` / `PUT /api/accounts/{accountId}` |
| COCRDLIC / COCRDSLC / COCRDUPC | `GET /api/cards?accountId=&cardNumber=&page=`, `GET` / `PUT /api/cards/{cardNumber}` |
| COTRN00C / COTRN01C / COTRN02C | `GET /api/transactions?startTransactionId=&page=`, `GET /api/transactions/{id}`, `POST /api/transactions` |
| COBIL00C | `POST /api/bill-payments` `{"accountId","confirm":"Y"}` |
| CORPT00C | `POST /api/reports/transactions` `{"reportType":"MONTHLY|YEARLY|CUSTOM","startDate","endDate","confirm":"Y"}` |
| COUSR00C-COUSR03C (admin) | `GET/POST /api/users`, `GET/PUT/DELETE /api/users/{userId}` |

```bash
curl -u USER0001:$CARDDEMO_SEED_USER_PASSWORD localhost:8080/api/accounts/00000000001
curl -u USER0001:$CARDDEMO_SEED_USER_PASSWORD -H 'Content-Type: application/json' \
     -d '{"accountId":"00000000001","confirm":"Y"}' localhost:8080/api/bill-payments
```

Errors return `{"status","message"}` with the original screen message, e.g. `You have nothing to pay...`.

## Batch jobs (admin)

| JCL / program | Job | Parameters |
|---|---|---|
| POSTTRAN / CBTRN02C | `postTransactionsJob` | `inputFile` (default `carddemo.batch.daily-transaction-file`), `format` |
| INTCALC / CBACT04C | `interestCalculationJob` | `parmDate` (YYYY-MM-DD, default today) |
| CREASTMT / CBSTM03A+B | `statementJob` | - |
| TRANREPT / CBTRN03C | `transactionReportJob` | `startDate`, `endDate` |
| CBEXPORT / CBIMPORT | `exportJob` / `importJob` | `file` |
| READACCT/READCARD/READXREF/READCUST | `masterFileListingJob` | - |

```bash
curl -u ADMIN001:$CARDDEMO_SEED_ADMIN_PASSWORD -X POST -H 'Content-Type: application/json' -d '{}' \
     localhost:8080/api/batch/jobs/postTransactionsJob   # JSON body required ({} = defaults)
curl -u ADMIN001:$CARDDEMO_SEED_ADMIN_PASSWORD -X POST -H 'Content-Type: application/json' \
     -d '{"parmDate":"2022-07-01"}' localhost:8080/api/batch/jobs/interestCalculationJob
```

Files go to `carddemo.batch.output-dir` (default `./output`) with owner-only permissions; export/import
`file` names are resolved inside that directory. Each transaction report run writes a new file
(`TRANREPT.D<timestamp>.G0001V00.txt`, ... like the GDG). Rejected daily transactions are stored in `daily_reject` and
the job ends with exit code `COMPLETED_WITH_REJECTS` (CBTRN02C return code 4). Transactions are insert-only,
so re-running POSTTRAN on the same file, or INTCALC with the same `parmDate`, fails (VSAM DUPREC) instead of
posting twice. Import only inserts records that do not exist yet.
Set `carddemo.scheduler.enabled=true` to run POSTTRAN daily on `carddemo.scheduler.cron` and INTCALC ->
CREASTMT monthly on `carddemo.scheduler.monthly-cron` (default: last day of the month, 23:00).

## Not migrated

IMS/DB2/MQ authorization extension (COPAUS*, `app-authorization-ims-db2-mq`), DB2 transaction-type
maintenance (COTRTLIC/COTRTUPC), and the assembler utilities: MVSWAIT is not needed, and COBDATFT /
CSUTLDTC are replaced by `CobolDates` (java.time).
