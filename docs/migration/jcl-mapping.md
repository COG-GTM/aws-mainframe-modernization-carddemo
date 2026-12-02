# JCL → batch framework mapping

Plan step s4.1 (phase *Migrate batch jobs*). How the batch-service framework
(`modernization/batch-service/src/main/java/com/carddemo/batch/framework`) stands in for JES, IDCAMS and the other
utilities the 38 JCL members use. Job and step names follow [ADR-0010](../adr/0010-batch-spring-batch-flow-and-triggers.md)
and [architecture.md §11](architecture.md#11-batch); job dispositions are in
[architecture.md §11.1](architecture.md#111-jcl-disposition).

## 1. Submitting a job (CLI)

```
java -jar batch-service.jar --job=<JCL member> [--parm=<EXEC PARM>] [--param=NAME=VALUE]...
                            [--dd=<DDNAME>=<path>|<GDG base>(0|-n|+1)]... [--sysin=<file>]
```

Jobs that call another service's `/internal/v1` endpoint (INTCALC → account-service) need a service token
(ADR-0008 / [architecture.md §10](architecture.md)). Give the CLI the batch-service client secret through env as
`CARDDEMO_INTERNALAUTH_CLIENTSECRET` (the value auth-service has as `CARDDEMO_AUTH_CLIENTS_BATCH_SECRET`; in Compose it
is in the `carddemo-secrets` volume at `batch/carddemo.internal-auth.client-secret`). Without it the job abends on its
first internal call. The token endpoint defaults to `http://localhost:8081/oauth2/token` (Compose's default auth-service
port); set `CARDDEMO_INTERNALAUTH_TOKENURI` when auth-service is published elsewhere.

| JCL | Framework | Job parameter | Identifies the instance |
|---|---|---|---|
| `//JOBNAME JOB`, member name | `--job=NAME` → the `Job` bean named after the member (`JclJobs.job`) | — | — |
| `EXEC PGM=...,PARM='...'` | `--parm=...` (at most 100 characters, as JCL) | `PARM` | yes |
| JCL symbols / business keys (`PARM-START-DATE`, request id) | `--param=NAME=VALUE` | `NAME` | yes |
| `//DDNAME DD DSN=...` | `--dd=DDNAME=path` or `--dd=DDNAME=BASE(n)`; a job may give a default | `DD.DDNAME` | no |
| `//SYSIN DD *` control cards | `--sysin=file` (file content) | `SYSIN` | no |

Identifying parameters key the job instance: relaunching the same values restarts a `FAILED`/`STOPPED` instance and
is refused for a `COMPLETED` one (L22). DD bindings and SYSIN are not identifying, so a restart can bind a corrected
input. Every argument is validated before any step runs (L23); unknown options are rejected.

## 2. Return codes and abends

| Mainframe | Framework | Process exit code |
|---|---|---|
| `MOVE n TO RETURN-CODE` in a step | `ReturnCode.set(contribution, n)`; the step stays `COMPLETED` (default flow transitions keep working) with exit description `RC000n`; `COND=` tests are a `JobExecutionDecider` on `ReturnCode.of(stepExecution)` | — |
| Job condition code (MAXCC) | highest return code over the **latest execution of every step of the instance**, so a restart keeps the codes of steps it skipped; job exit code `RCnnnn` | 0 / 4 / 8 / 12 (a RETURN-CODE above 255 exits as 255, never wrapping to 0) |
| `CALL 'CEE3ABD' USING ABCODE` (`9999-ABEND-PROGRAM`) | `throw BatchAbendException.cee3abd(abcode, program, paragraph)`; step and job `FAILED`, exit code `ABEND` | 16 |
| Unhandled condition (LE U4038) | any other exception; logged as `U4038` | 16 |
| JCL error (job not started) | unknown job, invalid arguments, completed instance: `JOB <name> NOT RUN RC=16: <reason>` | 16 |

Every abend is logged at ERROR as `JOB <job> STEP <step> ABEND U<code> PROGRAM <program> PARAGRAPH <paragraph>` and
`JOB <job> ENDED ABEND U<code> ...` (ADR-0007).

## 3. Restart

| Mainframe | Framework |
|---|---|
| Resubmit from the failed step (`RESTART=stepname`) | Relaunch with the same identifying parameters: completed steps are skipped, the failed step runs again |
| Checkpoint/restart inside a program | Chunk steps (`JclJobs.chunk`) checkpoint reader position and output length per committed chunk; `DatasetReader` resumes after the last committed record and `GenerationOutput` truncates its file to the last committed length |
| Relative GDG input (`BASE(0)`, `BASE(-1)`) | Resolved once per job instance and recorded in `batch.dataset_generation_use`; a restart reads the same absolute generation even if newer ones were cataloged since |
| Corrected input on restart | A rebound file DD must keep the records already committed (the restart skips that many); only the records after the failure point may change |
| Concurrent instances of one job | Readers and outputs hold per-execution state: declare `DatasetReader` and `GenerationOutput` as `@StepScope` beans |
| Run date of the job | `RUN-TIMESTAMP` frozen in the job execution context on the first execution and reused by every restart (L15) |
| IDCAMS step that failed | One transaction per IDCAMS step: a failed REPRO leaves the target unchanged and the restart repeats it |

## 4. GDG generations (DEFGDGB / DEFGDGD)

| Mainframe | Framework |
|---|---|
| `DEFINE GENERATIONDATAGROUP NAME(...) LIMIT(n) SCRATCH` | Row in `batch.gdg_base` (Flyway `V4__batch_gdg_catalog.sql`) with LIMIT, SCRATCH, RECFM and LRECL from the writing DD's DCB |
| `DSN=base(+1),DISP=(NEW,CATLG,DELETE)` | `GenerationOutput`: allocates `G<nnnn>V00` as a `PENDING` file under `carddemo.batch.datasets-root/<base>/`, cataloged when the step completes. A failed step leaves it `PENDING` (invisible to readers) so the restart can resume it, instead of deleting it |
| `DSN=base(+1)` read by a later step of the same job | Resolves to the generation that job instance allocated (`GdgCatalog.ownGeneration`) |
| `DSN=base(0)`, `base(-1)` | Newest / previous **cataloged** generation (`GdgCatalog.resolve`) |
| LIMIT reached, SCRATCH | Oldest cataloged generation becomes `ROLLED_OFF`; its file is deleted after the catalog change commits |
| Dataset storage | Compose mounts the `carddemo-datasets` volume at `/var/lib/carddemo/datasets` (`CARDDEMO_BATCH_DATASETS_ROOT`), so generations survive container recreation |
| IEBGENER copy to `base(+1)` (DEFGDGD) | `DatasetReader` → `GenerationOutput` |

Seeded bases:

| Base | LIMIT | RECFM / LRECL | Defined by |
|---|---|---|---|
| AWS.M2.CARDDEMO.TRANSACT.BKUP | 5 | FB 350 | DEFGDGB |
| AWS.M2.CARDDEMO.TRANSACT.DALY | 5 | FB 350 | DEFGDGB |
| AWS.M2.CARDDEMO.TRANREPT | 5 | FB 133 | DEFGDGB (REPTFILE's LIMIT(10) DEFINE would fail as a duplicate) |
| AWS.M2.CARDDEMO.TCATBALF.BKUP | 5 | FB 50 | DEFGDGB |
| AWS.M2.CARDDEMO.SYSTRAN | 5 | FB 350 | DEFGDGB |
| AWS.M2.CARDDEMO.TRANSACT.COMBINED | 5 | FB 350 | DEFGDGB |
| AWS.M2.CARDDEMO.TRANTYPE.BKUP | 5 | FB 60 | DEFGDGD |
| AWS.M2.CARDDEMO.TRANCATG.PS.BKUP | 5 | FB 60 | DEFGDGD |
| AWS.M2.CARDDEMO.DISCGRP.BKUP | 5 | FB 50 | DEFGDGD |
| AWS.M2.CARDDEMO.DALYREJS | 5 | FB 430 | DALYREJS |

## 5. IDCAMS and utility steps

`Idcams` provides the three step shapes: `noOp` (logged, RC 0), `deleteDefine` (truncate the target `ClusterStore`)
and `repro` (copy an input DD into a `ClusterStore` in file order; RC 4 when the input is empty, as IDCAMS reports no
records processed). A `ClusterStore` is the owning service's bulk API for its table (ADR-0004: batch-service never
writes another service's schema) or, for batch-owned work datasets, `JdbcWorkDataset` on
`batch.work_dataset_record`. SORT and SDSF (CEMT open/close) steps are ported with their jobs and the
CLOSEFIL/OPENFIL batch window, not here.

Every IDCAMS, REPROC, IEFBR14 and IEBGENER step of the inventory:

| JCL member | Step | Program | Command / DDs | Mapping |
|---|---|---|---|---|
| ACCTFILE | STEP05 | IDCAMS | DELETE AWS.M2.CARDDEMO.ACCTDATA.VSAM.KSDS | Truncate: `Idcams.deleteDefine` on account-service `account.accounts` |
| ACCTFILE | STEP10 | IDCAMS | DEFINE AWS.M2.CARDDEMO.ACCTDATA.VSAM.KSDS | No-op (table exists; the DELETE step truncates): `Idcams.noOp` on account-service `account.accounts` |
| ACCTFILE | STEP15 | IDCAMS | REPRO AWS.M2.CARDDEMO.ACCTDATA.PS → AWS.M2.CARDDEMO.ACCTDATA.VSAM.KSDS | Copy: `Idcams.repro` into account-service `account.accounts` bulk load (rows in file order) |
| CARDFILE | STEP05 | IDCAMS | DELETE AWS.M2.CARDDEMO.CARDDATA.VSAM.KSDS; DELETE AWS.M2.CARDDEMO.CARDDATA.VSAM.AIX | Truncate: `Idcams.deleteDefine` on card-service `card.cards`; AIX DELETE is a no-op (the index lives on the table) |
| CARDFILE | STEP10 | IDCAMS | DEFINE AWS.M2.CARDDEMO.CARDDATA.VSAM.KSDS | No-op (table exists; the DELETE step truncates): `Idcams.noOp` on card-service `card.cards` |
| CARDFILE | STEP15 | IDCAMS | REPRO AWS.M2.CARDDEMO.CARDDATA.PS → AWS.M2.CARDDEMO.CARDDATA.VSAM.KSDS | Copy: `Idcams.repro` into card-service `card.cards` bulk load (rows in file order) |
| CARDFILE | STEP40 | IDCAMS | DEFINE AWS.M2.CARDDEMO.CARDDATA.VSAM.AIX | No-op: `Idcams.noOp`; the alternate index is a Flyway index on the owning table |
| CARDFILE | STEP50 | IDCAMS | DEFINE AWS.M2.CARDDEMO.CARDDATA.VSAM.AIX.PATH | No-op: `Idcams.noOp`; the alternate index is a Flyway index on the owning table |
| CARDFILE | STEP60 | IDCAMS | BLDINDEX AWS.M2.CARDDEMO.CARDDATA.VSAM.KSDS | No-op: `Idcams.noOp`; the alternate index is a Flyway index on the owning table |
| CBEXPORT | STEP01 | IDCAMS | DELETE AWS.M2.CARDDEMO.EXPORT.DATA; DEFINE AWS.M2.CARDDEMO.EXPORT.DATA | Truncate: `Idcams.deleteDefine` on batch work dataset `EXPORT.DATA` (`batch.work_dataset_record`) |
| COMBTRAN | STEP10 | IDCAMS | REPRO AWS.M2.CARDDEMO.TRANSACT.COMBINED → AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS | Copy: `Idcams.repro` of `TRANSACT.COMBINED(+1)` into transaction-service `transaction.transactions` through its bulk insert; existing keys kept and reported (architecture.md §11.1) |
| CREASTMT | DELDEF01 | IDCAMS | DELETE AWS.M2.CARDDEMO.TRXFL.SEQ; DELETE AWS.M2.CARDDEMO.TRXFL.VSAM.KSDS; DEFINE AWS.M2.CARDDEMO.TRXFL.VSAM.KSDS | Truncate: `Idcams.deleteDefine` on batch work dataset `TRXFL` (`batch.work_dataset_record`); `TRXFL.SEQ` is a step-local sort file (no-op) |
| CREASTMT | STEP020 | IDCAMS | REPRO AWS.M2.CARDDEMO.TRXFL.SEQ → AWS.M2.CARDDEMO.TRXFL.VSAM.KSDS | Copy: `Idcams.repro` into batch work dataset `TRXFL` (`batch.work_dataset_record`) (SQL insert in file order) |
| CREASTMT | STEP030 | IEFBR14 | DELETE AWS.M2.CARDDEMO.STATEMNT.HTML, AWS.M2.CARDDEMO.STATEMNT.PS | No-op: outputs are written fresh by the step that creates them (`DISP=(MOD,DELETE,DELETE)` predelete) |
| CUSTFILE | STEP05 | IDCAMS | DELETE AWS.M2.CARDDEMO.CUSTDATA.VSAM.KSDS | Truncate: `Idcams.deleteDefine` on account-service `account.customers` |
| CUSTFILE | STEP10 | IDCAMS | DEFINE AWS.M2.CARDDEMO.CUSTDATA.VSAM.KSDS | No-op (table exists; the DELETE step truncates): `Idcams.noOp` on account-service `account.customers` |
| CUSTFILE | STEP15 | IDCAMS | REPRO AWS.M2.CARDDEMO.CUSTDATA.PS → AWS.M2.CARDDEMO.CUSTDATA.VSAM.KSDS | Copy: `Idcams.repro` into account-service `account.customers` bulk load (rows in file order) |
| DALYREJS | STEP05 | IDCAMS | DEFINE AWS.M2.CARDDEMO.DALYREJS | No-op: `Idcams.noOp`; GDG base seeded in `batch.gdg_base` by Flyway V4 (LIMIT, SCRATCH, RECFM, LRECL) |
| DEFCUST | STEP05 | IDCAMS | DELETE AWS.CCDA.CUSTDATA.CLUSTER | Not migrated (job not built, architecture.md §11.1) |
| DEFCUST | STEP05 | IDCAMS | DEFINE AWS.CUSTDATA.CLUSTER | Not migrated (job not built, architecture.md §11.1) |
| DEFGDGB | STEP05 | IDCAMS | DEFINE AWS.M2.CARDDEMO.TRANSACT.BKUP; DEFINE AWS.M2.CARDDEMO.TRANSACT.DALY; DEFINE AWS.M2.CARDDEMO.TRANREPT; DEFINE AWS.M2.CARDDEMO.TCATBALF.BKUP; DEFINE AWS.M2.CARDDEMO.SYSTRAN; DEFINE AWS.M2.CARDDEMO.TRANSACT.COMBINED | No-op: `Idcams.noOp`; GDG base seeded in `batch.gdg_base` by Flyway V4 (LIMIT, SCRATCH, RECFM, LRECL) |
| DEFGDGD | STEP10 | IDCAMS | DEFINE AWS.M2.CARDDEMO.TRANTYPE.BKUP | No-op: `Idcams.noOp`; GDG base seeded in `batch.gdg_base` by Flyway V4 (LIMIT, SCRATCH, RECFM, LRECL) |
| DEFGDGD | STEP20 | IEBGENER | COPY AWS.M2.CARDDEMO.TRANTYPE.PS → AWS.M2.CARDDEMO.TRANTYPE.BKUP | Copy to generation: `DatasetReader` → `GenerationOutput` writes AWS.M2.CARDDEMO.TRANTYPE.BKUP(+1) |
| DEFGDGD | STEP30 | IDCAMS | DEFINE AWS.M2.CARDDEMO.TRANCATG.PS.BKUP | No-op: `Idcams.noOp`; GDG base seeded in `batch.gdg_base` by Flyway V4 (LIMIT, SCRATCH, RECFM, LRECL) |
| DEFGDGD | STEP40 | IEBGENER | COPY AWS.M2.CARDDEMO.TRANCATG.PS → AWS.M2.CARDDEMO.TRANCATG.PS.BKUP | Copy to generation: `DatasetReader` → `GenerationOutput` writes AWS.M2.CARDDEMO.TRANCATG.PS.BKUP(+1) |
| DEFGDGD | STEP50 | IDCAMS | DEFINE AWS.M2.CARDDEMO.DISCGRP.BKUP | No-op: `Idcams.noOp`; GDG base seeded in `batch.gdg_base` by Flyway V4 (LIMIT, SCRATCH, RECFM, LRECL) |
| DEFGDGD | STEP60 | IEBGENER | COPY AWS.M2.CARDDEMO.DISCGRP.PS → AWS.M2.CARDDEMO.DISCGRP.BKUP | Copy to generation: `DatasetReader` → `GenerationOutput` writes AWS.M2.CARDDEMO.DISCGRP.BKUP(+1) |
| DISCGRP | STEP05 | IDCAMS | DELETE AWS.M2.CARDDEMO.DISCGRP.VSAM.KSDS | Truncate: `Idcams.deleteDefine` on transaction-service `transaction.disclosure_groups` (`POST /internal/v1/bulk-loads/disclosure_groups/truncate`) |
| DISCGRP | STEP10 | IDCAMS | DEFINE AWS.M2.CARDDEMO.DISCGRP.VSAM.KSDS | No-op (table exists; the DELETE step truncates): `Idcams.noOp` on transaction-service `transaction.disclosure_groups` |
| DISCGRP | STEP15 | IDCAMS | REPRO AWS.M2.CARDDEMO.DISCGRP.PS → AWS.M2.CARDDEMO.DISCGRP.VSAM.KSDS | Copy: `Idcams.repro` of DD `DISCGRP` (LS in ASCII, LRECL 50) into transaction-service `transaction.disclosure_groups` bulk load (rows in file order); job `com.carddemo.batch.discgrp` |
| DUSRSECJ | PREDEL | IEFBR14 | DELETE AWS.M2.CARDDEMO.USRSEC.PS | No-op: outputs are written fresh by the step that creates them (`DISP=(MOD,DELETE,DELETE)` predelete) |
| DUSRSECJ | STEP01 | IEBGENER | COPY AWS.M2.CARDDEMO.USRSEC.PS | No-op: sample users come from the data loader, `local` profile only (L36) |
| DUSRSECJ | STEP02 | IDCAMS | DELETE AWS.M2.CARDDEMO.USRSEC.VSAM.KSDS; DEFINE AWS.M2.CARDDEMO.USRSEC.VSAM.KSDS | Truncate: `Idcams.deleteDefine` on auth-service `auth.users` |
| DUSRSECJ | STEP03 | IDCAMS | REPRO AWS.M2.CARDDEMO.USRSEC.PS → AWS.M2.CARDDEMO.USRSEC.VSAM.KSDS | Copy: `Idcams.repro` into auth-service `auth.users` bulk load (rows in file order) |
| ESDSRRDS | PREDEL | IEFBR14 |  | Not migrated (job not built, architecture.md §11.1) |
| ESDSRRDS | STEP01 | IEBGENER |  | Not migrated (job not built, architecture.md §11.1) |
| ESDSRRDS | STEP02 | IDCAMS | DELETE AWS.M2.CARDDEMO.USRSEC.VSAM.ESDS; DEFINE AWS.M2.CARDDEMO.USRSEC.VSAM.ESDS | Not migrated (job not built, architecture.md §11.1) |
| ESDSRRDS | STEP03 | IDCAMS | REPRO AWS.M2.CARDDEMO.ESDSRRDS.PS → AWS.M2.CARDDEMO.USRSEC.VSAM.ESDS | Not migrated (job not built, architecture.md §11.1) |
| ESDSRRDS | STEP04 | IDCAMS | DELETE AWS.M2.CARDDEMO.USRSEC.VSAM.RRDS; DEFINE AWS.M2.CARDDEMO.USRSEC.VSAM.RRDS | Not migrated (job not built, architecture.md §11.1) |
| ESDSRRDS | STEP05 | IDCAMS | REPRO AWS.M2.CARDDEMO.ESDSRRDS.PS → AWS.M2.CARDDEMO.USRSEC.VSAM.RRDS | Not migrated (job not built, architecture.md §11.1) |
| INTRDRJ1 | IDCAMS | IDCAMS | REPRO AWS.M2.CARDEMO.FTP.TEST → AWS.M2.CARDEMO.FTP.TEST.BKUP | Not migrated (job not built, architecture.md §11.1) |
| INTRDRJ1 | STEP01 | IEBGENER |  | Not migrated (job not built, architecture.md §11.1) |
| INTRDRJ2 | IDCAMS | IDCAMS | REPRO AWS.M2.CARDEMO.FTP.TEST.BKUP → AWS.M2.CARDEMO.FTP.TEST.BKUP.INTRDR | Not migrated (job not built, architecture.md §11.1) |
| PRTCATBL | DELDEF | IEFBR14 | DELETE AWS.M2.CARDDEMO.TCATBALF.REPT | No-op: outputs are written fresh by the step that creates them (`DISP=(MOD,DELETE,DELETE)` predelete) |
| PRTCATBL | STEP05R | REPROC | REPRO AWS.M2.CARDDEMO.TCATBALF.VSAM.KSDS → AWS.M2.CARDDEMO.TCATBALF.BKUP(+1) | Unload to generation: rows of transaction-service `transaction.tran_cat_balances` in key order → `GenerationOutput` AWS.M2.CARDDEMO.TCATBALF.BKUP(+1) |
| READACCT | PREDEL | IEFBR14 | DELETE AWS.M2.CARDDEMO.ACCTDATA.PSCOMP, AWS.M2.CARDDEMO.ACCTDATA.ARRYPS, AWS.M2.CARDDEMO.ACCTDATA.VBPS | Folded into STEP05 (so a restart repeats it): after the DD bindings are checked, the three outputs are deleted before CBACT01C writes them again |
| REPTFILE | STEP05 | IDCAMS | DEFINE AWS.M2.CARDDEMO.TRANREPT | No-op: `Idcams.noOp`; GDG base seeded in `batch.gdg_base` by Flyway V4 (LIMIT, SCRATCH, RECFM, LRECL); DEFGDGB already defines TRANREPT with LIMIT(5), which is kept |
| TCATBALF | STEP05 | IDCAMS | DELETE AWS.M2.CARDDEMO.TCATBALF.VSAM.KSDS | Truncate: `Idcams.deleteDefine` on transaction-service `transaction.tran_cat_balances` |
| TCATBALF | STEP10 | IDCAMS | DEFINE AWS.M2.CARDDEMO.TCATBALF.VSAM.KSDS | No-op (table exists; the DELETE step truncates): `Idcams.noOp` on transaction-service `transaction.tran_cat_balances` |
| TCATBALF | STEP15 | IDCAMS | REPRO AWS.M2.CARDDEMO.TCATBALF.PS → AWS.M2.CARDDEMO.TCATBALF.VSAM.KSDS | Copy: `Idcams.repro` into transaction-service `transaction.tran_cat_balances` bulk load (rows in file order) |
| TRANBKP | STEP05R | REPROC | REPRO AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS → AWS.M2.CARDDEMO.TRANSACT.BKUP(+1) | Unload to generation: rows of transaction-service `transaction.transactions` in key order → `GenerationOutput` AWS.M2.CARDDEMO.TRANSACT.BKUP(+1) |
| TRANBKP | STEP05 | IDCAMS | DELETE AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS; DELETE AWS.M2.CARDDEMO.TRANSACT.VSAM.AIX | Keyed delete: after STEP05R cataloged BKUP(+1), transaction-service `POST /internal/v1/bulk-loads/transactions/delete` removes exactly the rows in that generation (architecture.md §11.1) |
| TRANBKP | STEP10 | IDCAMS | DEFINE AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS | No-op: the table is defined by Flyway; STEP05 empties it of the backed-up rows instead of redefining it |
| TRANCATG | STEP05 | IDCAMS | DELETE AWS.M2.CARDDEMO.TRANCATG.VSAM.KSDS | Truncate: `Idcams.deleteDefine` on transaction-service `transaction.tran_categories` |
| TRANCATG | STEP10 | IDCAMS | DEFINE AWS.M2.CARDDEMO.TRANCATG.VSAM.KSDS | No-op (table exists; the DELETE step truncates): `Idcams.noOp` on transaction-service `transaction.tran_categories` |
| TRANCATG | STEP15 | IDCAMS | REPRO AWS.M2.CARDDEMO.TRANCATG.PS → AWS.M2.CARDDEMO.TRANCATG.VSAM.KSDS | Copy: `Idcams.repro` into transaction-service `transaction.tran_categories` bulk load (rows in file order) |
| TRANFILE | STEP05 | IDCAMS | DELETE AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS; DELETE AWS.M2.CARDDEMO.TRANSACT.VSAM.AIX | Truncate: `Idcams.deleteDefine` on transaction-service `transaction.transactions`; AIX DELETE is a no-op (the index lives on the table) |
| TRANFILE | STEP10 | IDCAMS | DEFINE AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS | No-op (table exists; the DELETE step truncates): `Idcams.noOp` on transaction-service `transaction.transactions` |
| TRANFILE | STEP15 | IDCAMS | REPRO AWS.M2.CARDDEMO.DALYTRAN.PS.INIT → AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS | Copy: `Idcams.repro` of `DALYTRAN.PS.INIT` into transaction-service `transaction.transactions` bulk load |
| TRANFILE | STEP20 | IDCAMS | DEFINE AWS.M2.CARDDEMO.TRANSACT.VSAM.AIX | No-op: `Idcams.noOp`; the alternate index is a Flyway index on the owning table |
| TRANFILE | STEP25 | IDCAMS | DEFINE AWS.M2.CARDDEMO.TRANSACT.VSAM.AIX.PATH | No-op: `Idcams.noOp`; the alternate index is a Flyway index on the owning table |
| TRANFILE | STEP30 | IDCAMS | BLDINDEX AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS | No-op: `Idcams.noOp`; the alternate index is a Flyway index on the owning table |
| TRANIDX | STEP20 | IDCAMS | DEFINE AWS.M2.CARDDEMO.TRANSACT.VSAM.AIX | No-op: `Idcams.noOp`; the alternate index is a Flyway index on the owning table |
| TRANIDX | STEP25 | IDCAMS | DEFINE AWS.M2.CARDDEMO.TRANSACT.VSAM.AIX.PATH | No-op: `Idcams.noOp`; the alternate index is a Flyway index on the owning table |
| TRANIDX | STEP30 | IDCAMS | BLDINDEX AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS | No-op: `Idcams.noOp`; the alternate index is a Flyway index on the owning table |
| TRANREPT | STEP05R | REPROC | REPRO AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS → AWS.M2.CARDDEMO.TRANSACT.BKUP(+1) | Unload to generation: rows of transaction-service `transaction.transactions` in key order → `GenerationOutput` AWS.M2.CARDDEMO.TRANSACT.BKUP(+1) |
| TRANTYPE | STEP05 | IDCAMS | DELETE AWS.M2.CARDDEMO.TRANTYPE.VSAM.KSDS | Truncate: `Idcams.deleteDefine` on transaction-service `transaction.tran_types` |
| TRANTYPE | STEP10 | IDCAMS | DEFINE AWS.M2.CARDDEMO.TRANTYPE.VSAM.KSDS | No-op (table exists; the DELETE step truncates): `Idcams.noOp` on transaction-service `transaction.tran_types` |
| TRANTYPE | STEP15 | IDCAMS | REPRO AWS.M2.CARDDEMO.TRANTYPE.PS → AWS.M2.CARDDEMO.TRANTYPE.VSAM.KSDS | Copy: `Idcams.repro` into transaction-service `transaction.tran_types` bulk load (rows in file order) |
| XREFFILE | STEP05 | IDCAMS | DELETE AWS.M2.CARDDEMO.CARDXREF.VSAM.KSDS; DELETE AWS.M2.CARDDEMO.CARDXREF.VSAM.AIX | Truncate: `Idcams.deleteDefine` on account-service `account.card_xref`; AIX DELETE is a no-op (the index lives on the table) |
| XREFFILE | STEP10 | IDCAMS | DEFINE AWS.M2.CARDDEMO.CARDXREF.VSAM.KSDS | No-op (table exists; the DELETE step truncates): `Idcams.noOp` on account-service `account.card_xref` |
| XREFFILE | STEP15 | IDCAMS | REPRO AWS.M2.CARDDEMO.CARDXREF.PS → AWS.M2.CARDDEMO.CARDXREF.VSAM.KSDS | Copy: `Idcams.repro` into account-service `account.card_xref` bulk load (rows in file order) |
| XREFFILE | STEP20 | IDCAMS | DEFINE AWS.M2.CARDDEMO.CARDXREF.VSAM.AIX | No-op: `Idcams.noOp`; the alternate index is a Flyway index on the owning table |
| XREFFILE | STEP25 | IDCAMS | DEFINE AWS.M2.CARDDEMO.CARDXREF.VSAM.AIX.PATH | No-op: `Idcams.noOp`; the alternate index is a Flyway index on the owning table |
| XREFFILE | STEP30 | IDCAMS | BLDINDEX AWS.M2.CARDDEMO.CARDXREF.VSAM.KSDS | No-op: `Idcams.noOp`; the alternate index is a Flyway index on the owning table |
| REPROC (proc) | PRC001 | IDCAMS | REPRO FILEIN → FILEOUT (control card REPROCT) | Shared unload step: owning service unload → `GenerationOutput` (see the REPROC rows) |
| TRANREPT (proc) | STEP01R | REPROC | REPRO AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS → AWS.M2.CARDDEMO.TRANSACT.BKUP(+1) | Unload to generation: rows of transaction-service `transaction.transactions` in key order → `GenerationOutput` AWS.M2.CARDDEMO.TRANSACT.BKUP(+1) |
| TRANREPT | STEP05R (SORT) | SORT | INCLUDE TRAN-PROC-DT in PARM-START-DATE..PARM-END-DATE; SORT TRAN-CARD-NUM → AWS.M2.CARDDEMO.TRANSACT.DALY(+1) | Ordered query: `tranrept.TranReptSort` (date filter on the bytes, stable sort by card) → step `STEP05R-SORT` writes DALY(+1) |
| CREASTMT | STEP010 | SORT | SORT (TRAN-CARD-NUM, TRAN-ID); OUTREC card first → AWS.M2.CARDDEMO.TRXFL.SEQ | Ordered query: `creastmt.CreaStmtSort` (byte order of the CH keys), then STEP020 `Idcams.repro` into work dataset `TRXFL` |
| PRTCATBL | STEP10R | SORT | SORT (TRANCAT-ACCT-ID ZD, TRANCAT-TYPE-CD CH, TRANCAT-CD ZD); OUTREC EDIT=(TTTTTTTTT.TT) → AWS.M2.CARDDEMO.TCATBALF.REPT | Ordered query: `prtcatbl.CategoryBalanceSort`; the 41-byte OUTREC is cut to LRECL 40 (one trailing blank dropped) |

## 6. Report and statement programs (s4.5)

| Job | Step | Program | Java | Golden set |
|---|---|---|---|---|
| TRANREPT | STEP10R | CBTRN03C | `tranrept.TransactionReport` (133-byte report; keeps the NEXT SENTENCE stop, the doubled last amount, the missing last account total and the S9(09)V99 truncation) | `TRANREPT.tsv`, GoldenSetIT TRANREPT and TRANREPT-DATEPARM |
| CREASTMT | STEP040 | CBSTM03A + CBSTM03B | `creastmt.CustomerStatements`, `creastmt.StatementFiles` (80-byte text, 100-byte HTML; RC 16 abend past 51 cards or 10 transactions per card) | `CREASTMT.tsv`, GoldenSetIT CREASTMT (reference shims: `src/test/cobol/cpy/CUSTREC.cpy`, TIOT walk commented out) |
| PRTCATBL | STEP10R | SORT only | `prtcatbl.CategoryBalanceSort` | `GoldenSetIT.prtcatblMatchesTheJclSortUnderGnuCobol` against the reference-only `verification/src/test/cobol/PRTCATBL.cbl` (a COBOL SORT re-doing the JCL SORT FIELDS/OUTREC; no COBOL program exists for the step), plus unit test `CategoryBalanceSortTest` |

## 7. s4.6 utilities, readers and housekeeping jobs

| JCL member | Java | Notes |
|---|---|---|
| READCARD / READXREF / READCUST | Jobs in `com.carddemo.batch.readcard` / `readxref` / `readcust`, step `STEP05` | CBACT02C / CBACT03C / CBCUS01C: every KSDS record DISPLAYed in key order. The KSDS DD is its unload (`--dd=CARDFILE=...`); DISPLAY lines go to the log and to `--dd=SYSOUT=...`. Golden set: SYSOUT and KSDS state |
| CBEXPORT | Job `com.carddemo.batch.cbexport`: `STEP01` `Idcams.deleteDefine` on work dataset `EXPORT.DATA`, `STEP02` CBEXPORT | CVEXPORT records (COMP/COMP-3 big-endian) in key order to EXPFILE (FB 500) and `EXPORT.DATA`; EXP-CARD-CVV-CD is always 000 (d-cvv-storage = drop-cvv). `--param=CODEPAGE=EBCDIC` writes EXPFILE in cp037 as z/OS does (DISPLAY bytes and overpunched signs translated, COMP/COMP-3 unchanged); ASCII is the default and `EXPORT.DATA` stays ASCII. Input: the four master KSDS as unloaded from PostgreSQL (s3.4). Golden set: EXPFILE, SYSOUT and the four tables unloaded after the run |
| CBIMPORT | Job `com.carddemo.batch.cbimport`, step `STEP01` | EXPFILE (FB 500; `--param=CODEPAGE=EBCDIC` for a cp037 z/OS branch export, ASCII by default) split into CUSTOUT/ACCTOUT/XREFOUT/TRNXOUT/CARDOUT; FILLER left as binary zeros (L9); unknown types to ERROUT. CBIMPORT.jcl has no CARDOUT DD (source defect: OPEN OUTPUT would fail on z/OS); the Java job requires `--dd=CARDOUT=...`. CARD-CVV-CD is written as 000 (d-cvv-storage = drop-cvv). The five outputs are then loaded through the owning services' `POST /internal/v1/bulk-loads/{table}` (account-service `customers`/`accounts`/`card_xref`, card-service `cards`, transaction-service `transactions`; s3.3 conversion rules); an existing key is kept and ends the step RC 8 |
| WAITSTEP | Job `com.carddemo.batch.waitstep`, step `WAIT` | COBSWAIT/MVSWAIT: SYSIN columns 1-8 = wait in hundredths of a second (`--sysin=path`). SYSIN does not identify the instance, so each new wait takes a fresh `--param=RUN=<id>`; the same parameters relaunch a completed instance as not run (RC 16) |
| TRANBKP | Job `com.carddemo.batch.tranbkp`: `STEP05R` (REPROC), `STEP05`, `STEP10` | In the JCL's order. STEP05R unloads `transaction.transactions` in key order (transaction-service `GET /internal/v1/bulk-loads/transactions`) to `TRANSACT.BKUP(+1)`, cataloged only when the write completes (RC 4 when empty). STEP05 then calls `POST /internal/v1/bulk-loads/transactions/delete` with that generation's records: an idempotent delete of exactly those keys, so a posting stored after the unload survives. A restart after a failed STEP05 reruns only STEP05 against the same generation, and a restarted STEP05R that finds its generation cataloged does not unload again. STEP10 is a no-op (Flyway) |
| COMBTRAN | Job `com.carddemo.batch.combtran`: `STEP05R` (SORT), `STEP10` (REPRO) | SORTIN `TRANSACT.BKUP(0)` + SORTIN2 `SYSTRAN(0)` sorted on TRAN-ID (stable) to `TRANSACT.COMBINED(+1)`; SYSTRAN is read in the code page INTCALC wrote it (`--param=CODEPAGE`, ASCII by default). STEP10 loads it through transaction-service `POST /internal/v1/bulk-loads/transactions`, keeping existing keys and ending RC 8 on duplicates; TRANSACT defaults to an overridden SORTOUT file |
| NIGHTLY (CardDemo.ca7 / CardDemo.controlm) | Job `com.carddemo.batch.schedule`: steps `CLCIFIL`, one `ChainedJobStep` per job, `INTCALCI` / `CREASTMI` (unloads of the KSDSs earlier jobs rewrote), `OPCIFIL` | The nightly cycle of architecture.md §11. Each job runs as its own instance with `--param=CYCLE=<cycle instance>`; WAITSTEP gets the in-stream SYSIN card (`--param=WAIT`, default `00003600` as WAITSTEP.jcl). `--param=DALYTRAN-INSTANCE=NONE` (required: a staging id or `NONE`; the cron trigger passes `NONE` when nothing is staged) skips POSTTRAN with RC 0 and a log line instead of running it on an empty input: CBTRN02C on an empty DALYTRAN posts nothing, writes no reject and ends RC 0, and the skip leaves the same tables (no empty DALYREJS(+1) is cataloged). One cycle per `CYCLE-DATE`: a second cycle for a date is refused (NOT RUN RC 16) |
| CLOSEFIL / OPENFIL | Jobs in `com.carddemo.batch.batchwindow`, steps `CLCIFIL` / `OPCIFIL` (`allowStartIfComplete`) | `batch.batch_window` (Flyway V7). Online services set `carddemo.batch-window.url`/`files`; `BatchWindowFilter` (carddemo-common) answers 503 `NOTOPEN` while a file they use is closed. Online services poll `GET /internal/v1/batch-window/closed-files` (`@InternalApi`: auth, account, transaction). Operators run `--job=CLOSEFIL --param=WINDOW=<id>` / `--job=OPENFIL --param=WINDOW=<id>` with a fresh `WINDOW` per batch window, since a completed instance is not run again (RC 16); standalone OPENFIL reopens every standalone CLOSEFIL row whatever its parameters. There is no HTTP operator endpoint |
| DALYREJS | No job | GDG base seeded by batch Flyway V4 (§4) |
| TRANIDX | No job | AIX = transaction-service Flyway index `proc_ts` (V2) |
| ACCTFILE, CARDFILE, CUSTFILE, XREFFILE, TRANFILE, TCATBALF, DISCGRP, TRANTYPE, TRANCATG (DEFINE steps) | No job | Clusters are the owning services' Flyway tables (§5 rows) |
