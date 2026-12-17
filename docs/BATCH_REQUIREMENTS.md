# CardDemo Batch Requirements (Base Application)

This document describes, in plain English, what the CardDemo base application's batch processing does today. It is written to support modernization planning. It does not propose a design.

## 1. Scope and how to read this document

**In scope:** the base application's batch jobs, JCL, PROCs, control cards, batch COBOL programs, and the Control-M and CA 7 schedule exports under `app/`.

**Out of scope:** the optional Db2, IMS and MQ modules under `app/app-*`. Where a base schedule depends on an optional job (for example `CBPAUP0J` or `MNTTRDB2`), this document says so and stops there.

**Citations.** Every statement cites the source as `path:line` or `path:start-end`, relative to the repository root.

**Proven vs. unproven.**
- A statement with a citation and no qualifier is read directly from the source.
- A statement marked **Unproven** is an inference or a gap. Each one has a matching entry in [Section 9, Open questions](#9-open-questions).

**Method.** The inventory and data flow were mapped with the deterministic scanner in `COG-GTM/devin-mainframe-cobol-toolbox` (`mftb 0.2.3`), run against base directories only. Then the cited sources were read by hand. Scanner counts and known scanner limits are in [Section 10](#10-scanner-results-and-limits). The scanner output (`store/`) is not committed.

## 2. Batch at a glance

CardDemo is a credit card system. CICS screens maintain accounts, cards, users and transactions. Batch does the work that changes balances in bulk: posting the day's transactions, charging monthly interest, backing up transactions and printing statements (README.md:207-232).

The batch jobs that change business data:

| Job | Program | What it does | Schedule |
| :-- | :-- | :-- | :-- |
| POSTTRAN | CBTRN02C | Posts the daily transaction file to accounts, category balances and the transaction master (app/jcl/POSTTRAN.jcl:20-23) | CA 7 only (app/scheduler/CardDemo.ca7:70) |
| INTCALC | CBACT04C | Computes monthly interest and writes interest transactions (app/jcl/INTCALC.jcl:20-22) | Control-M `MONTHLY` folder, no run days stated (app/scheduler/CardDemo.controlm:64-69) |
| COMBTRAN | SORT, IDCAMS | Merges the latest transaction backup with interest transactions and reloads the transaction master (app/jcl/COMBTRAN.jcl:20-48) | Control-M `MONTHLY` folder, no run days stated (app/scheduler/CardDemo.controlm:64, app/scheduler/CardDemo.controlm:75) |
| TRANBKP | IDCAMS | Backs up the transaction master, then recreates it empty (app/jcl/TRANBKP.jcl:21-53) | Control-M daily (app/scheduler/CardDemo.controlm:8) |
| CREASTMT | SORT, IDCAMS, CBSTM03A | Prints account statements in text and HTML (app/jcl/CREASTMT.JCL:19-96) | CA 7 only (app/scheduler/CardDemo.ca7:468) |
| TRANREPT | SORT, CBTRN03C | Prints the transaction detail report for a date range (app/jcl/TRANREPT.jcl:21-80) | Not scheduled. Submitted from the CICS report screen (app/cbl/CORPT00C.cbl:94, app/cbl/CORPT00C.cbl:515-518) |

The README gives the full intended run order: close CICS files, load reference files, recreate an empty transaction master with `TRANBKP` (README.md:218), `POSTTRAN`, `INTCALC`, `TRANBKP` again as a backup, `COMBTRAN`, `CREASTMT`, `TRANIDX`, open CICS files (README.md:211-232). Neither scheduler export runs that whole sequence (see Section 3).

## 3. Schedules and triggers

### 3.1 Control-M (app/scheduler/CardDemo.controlm)

The Control-M export is XML. Jobs inside a folder are chained by `OUTCOND`/`INCOND` conditions, so each job waits for the previous one to finish OK (app/scheduler/CardDemo.controlm:5, app/scheduler/CardDemo.controlm:9).

| Folder | Jobs in order | When | Source |
| :-- | :-- | :-- | :-- |
| DAILY-TransactionBackup | CLOSEFIL, TRANBKP, WAITSTEP, OPENFIL | `DAYS="ALL"`, `TIMETO="23:00"` | app/scheduler/CardDemo.controlm:3-24 |
| WEEKLY-TransactionTypesDBRefresh | MNTTRDB2 (optional Db2 job) only. Its condition starts the two Saturday SMART folders below | MNTTRDB2 has no stated days | app/scheduler/CardDemo.controlm:26-30 |
| DisclosureGroupsRefresh (separate SMART folder) | CLOSEFIL, DISCGRP, WAITSTEP, OPENFIL | `DAYS="SA"` (Saturday), after the MNTTRDB2 condition | app/scheduler/CardDemo.controlm:32-50 |
| TransactionTypesDBRefresh (separate SMART folder) | TRANEXTR (optional Db2 job) | `DAYS="SA"`, after the MNTTRDB2 condition | app/scheduler/CardDemo.controlm:57-59 |
| MONTHLY-InterestCalculation | CLOSEFIL, INTCALC, COMBTRAN, WAITSTEP, OPENFIL | No days stated | app/scheduler/CardDemo.controlm:64-90 |

Requirements and facts:
- Every Control-M job sets a rerun limit of 5 (`MAXRERUN="5"`), for example app/scheduler/CardDemo.controlm:4 and app/scheduler/CardDemo.controlm:69. The export states no rerun action, so this does not prove the scheduler resubmits a failed job, and it does not prove the job is safe to rerun (see Section 7).
- The disclosure-group refresh only starts after condition `WEEKLY-TransactionTypesDBRefresh-MNTTRDB2`, which comes from the optional Db2 job (app/scheduler/CardDemo.controlm:26-33). **Unproven:** what triggers it in a base-only install (Q18).
- Both Saturday SMART folders delete that same condition when they end (app/scheduler/CardDemo.controlm:55, app/scheduler/CardDemo.controlm:62). **Unproven:** if one folder finishes before the other starts, the second may never start (Q18).
- The monthly folder states no run days, so "monthly" comes only from the folder name (app/scheduler/CardDemo.controlm:64-69). **Unproven:** the real frequency and calendar (Q17).
- Export quality: WAITSTEP and OPENFIL both carry `JOBISN="4"` in the monthly folder (app/scheduler/CardDemo.controlm:81, app/scheduler/CardDemo.controlm:87). TRANEXTR names `WEEKLY-DisclosureGroupsRefresh` as its parent folder although it sits in the TransactionTypesDBRefresh table (app/scheduler/CardDemo.controlm:57-58). Run order still follows the conditions.

### 3.2 CA 7 (app/scheduler/CardDemo.ca7)

The CA 7 file is a set of `LJOB,JOB=...,LIST=ALL` report listings, not a native export. Each listing names the jobs it triggers. There are three trigger strings, each bracketed by CLOSEFIL and OPENFIL:

1. **Daily posting:** CLOSEFIL, CBPAUP0J, POSTTRAN, WAITSTEP, OPENFIL (app/scheduler/CardDemo.ca7:18-124).
2. **Reference reloads and prints:** CLOSEFIL, TRANTYPE, WAITSTEP, then two branches (CLOSEFIL1 then TRANCATG, and CLOSEFIL2 then TCATBALF). Each branch triggers its own WAITSTEP, and each of those triggers CLOSEFIL (app/scheduler/CardDemo.ca7:216-217, app/scheduler/CardDemo.ca7:297-303, app/scheduler/CardDemo.ca7:329-340). CLOSEFIL then runs READACCT, READCARD, READCUST, READXREF, WAITSTEP, OPENFIL (app/scheduler/CardDemo.ca7:159-453).
3. **Statements and reports:** CLOSEFIL, CREASTMT, TXT2PDF1, WAITSTEP, OPENFIL, CLOSEFIL, PRTCATBL, WAITSTEP, OPENFIL (app/scheduler/CardDemo.ca7:465-569).

Requirements and facts:
- POSTTRAN runs after `CBPAUP0J`, the authorization purge job from the optional IMS module (app/scheduler/CardDemo.ca7:43, app/scheduler/CardDemo.ca7:70). Its JCL is outside this scope.
- The listings give earliest start, runtime and a restart counter (app/scheduler/CardDemo.ca7:18), but no frequency, window, deadline or owner. The scanner records this gap.
- **Unproven:** which scheduler is the system of record (Q3).

### 3.3 Control-M vs. CA 7

| Topic | Control-M | CA 7 |
| :-- | :-- | :-- |
| Format | XML folders with conditions | LJOB report listings with trigger lists |
| POSTTRAN (daily posting) | Not present | After CBPAUP0J (app/scheduler/CardDemo.ca7:70) |
| TRANBKP (backup) | Daily (app/scheduler/CardDemo.controlm:8) | Not present |
| INTCALC, COMBTRAN (interest) | Monthly (app/scheduler/CardDemo.controlm:69-75) | Not present |
| CREASTMT (statements) | Not present | Yes (app/scheduler/CardDemo.ca7:468) |
| Reference reloads | DISCGRP on Saturday | TRANTYPE, TRANCATG, TCATBALF |
| Frequency | Daily `ALL`, Saturday `SA`, monthly not stated | Not stated |
| Rerun | MAXRERUN 5 per job | Restart counter only |

The two exports schedule different jobs. Together they cover most of the README sequence. Neither one covers all of it.

### 3.4 CICS file bracketing

Every schedule string starts with CLOSEFIL and ends with OPENFIL. These jobs use SDSF to issue `CEMT SET FIL(...) CLO` and `OPE` for TRANSACT, CCXREF, ACCTDAT, CXACAIX and USRSEC in region CICSAWSA (app/jcl/CLOSEFIL.jcl:22-30, app/jcl/OPENFIL.jcl:22-30). Requirement: while batch runs, online users cannot use those files. Some reload jobs also close their own files first: CARDFILE closes CARDDAT and CARDAIX, CUSTFILE closes CUSTDAT, and TRANFILE closes TRANSACT and CXACAIX (app/jcl/CARDFILE.jcl:22-28, app/jcl/CUSTFILE.jcl:21-27, app/jcl/TRANFILE.jcl:22-28). WAITSTEP runs COBSWAIT, which pauses for a number of centiseconds read from SYSIN (app/jcl/WAITSTEP.jcl:20-22, app/cbl/COBSWAIT.cbl:34-38).

## 4. Business job requirements

### 4.1 POSTTRAN: post the daily transactions (CBTRN02C)

**Inputs and outputs** (app/jcl/POSTTRAN.jcl:23-41)

| DD | Dataset | Use |
| :-- | :-- | :-- |
| DALYTRAN | AWS.M2.CARDDEMO.DALYTRAN.PS | Read: the day's transactions (app/cbl/CBTRN02C.cbl:238) |
| XREFFILE | AWS.M2.CARDDEMO.CARDXREF.VSAM.KSDS | Read: card to account lookup (app/cbl/CBTRN02C.cbl:275) |
| ACCTFILE | AWS.M2.CARDDEMO.ACCTDATA.VSAM.KSDS | Read and update (app/cbl/CBTRN02C.cbl:311) |
| TCATBALF | AWS.M2.CARDDEMO.TCATBALF.VSAM.KSDS | Read and update (app/cbl/CBTRN02C.cbl:329) |
| TRANFILE | AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS | Written, opened OUTPUT (app/cbl/CBTRN02C.cbl:256) |
| DALYREJS | AWS.M2.CARDDEMO.DALYREJS(+1) | Written: rejected records, new generation (app/cbl/CBTRN02C.cbl:293, app/jcl/POSTTRAN.jcl:34-38) |

**Processing rules**
1. Read each daily transaction until end of file (app/cbl/CBTRN02C.cbl:202-219).
2. Validate it (app/cbl/CBTRN02C.cbl:370-422). The checks and reject codes:

   | Code | Rule | Source |
   | :-- | :-- | :-- |
   | 100 | Card number is not in the cross-reference file | app/cbl/CBTRN02C.cbl:380-388 |
   | 101 | The card's account is not in the account file | app/cbl/CBTRN02C.cbl:393-400 |
   | 102 | Over limit: cycle credits minus cycle debits plus the amount exceeds the credit limit | app/cbl/CBTRN02C.cbl:403-412 |
   | 103 | The transaction's original date is after the account expiration date | app/cbl/CBTRN02C.cbl:414-419 |

   Codes 102 and 103 are checked one after the other. If both fail, the record carries 103 (app/cbl/CBTRN02C.cbl:407-419).
3. A rejected record is written to DALYREJS with its reason code and description (app/cbl/CBTRN02C.cbl:446-464).
4. A valid record is posted in this order (app/cbl/CBTRN02C.cbl:424-444):
   - Add the amount to the category balance for account, type and category. If none exists yet, create it (app/cbl/CBTRN02C.cbl:467-541).
   - Add the amount to the account's current balance. Add it to cycle credit if zero or positive, or to cycle debit if negative (app/cbl/CBTRN02C.cbl:545-552).
   - Write the transaction to the transaction master with a processing timestamp (app/cbl/CBTRN02C.cbl:437-438, app/cbl/CBTRN02C.cbl:562-578).
5. At the end, display processed and rejected counts. Return code 4 if anything was rejected (app/cbl/CBTRN02C.cbl:227-232).
6. Any file error other than not-found abends the program through CEE3ABD (app/cbl/CBTRN02C.cbl:707-711).

**Unproven or open:** the transaction master is opened OUTPUT, which expects an empty cluster (Q5). A failed account rewrite gets code 109 but is still posted, and any other rewrite error is not checked at all (app/cbl/CBTRN02C.cbl:554-559) (Q11). There is no checkpoint (Q13).

### 4.2 INTCALC: monthly interest (CBACT04C)

**Inputs and outputs** (app/jcl/INTCALC.jcl:22-41)

| DD | Dataset | Use |
| :-- | :-- | :-- |
| PARM | `'2022071800'` | Hard-coded prefix for interest transaction IDs (app/jcl/INTCALC.jcl:22). The transaction timestamps come from the clock at run time (app/cbl/CBACT04C.cbl:476-480, app/cbl/CBACT04C.cbl:497-498) |
| TCATBALF | TCATBALF.VSAM.KSDS | Read in key order (app/cbl/CBACT04C.cbl:236) |
| XREFFILE / XREFFIL1 | CARDXREF KSDS and account-ID AIX path | Read by account ID (app/cbl/CBACT04C.cbl:34-39) |
| DISCGRP | DISCGRP.VSAM.KSDS | Read: interest rates |
| ACCTFILE | ACCTDATA.VSAM.KSDS | Read and update (app/cbl/CBACT04C.cbl:291) |
| TRANSACT | AWS.M2.CARDDEMO.SYSTRAN(+1) | Written: interest transactions (app/cbl/CBACT04C.cbl:309) |

**Processing rules**
1. Read category balance records in account order (app/cbl/CBACT04C.cbl:188-193).
2. When the account changes, save the previous account, then read the new account and its card cross-reference (app/cbl/CBACT04C.cbl:194-205).
3. Look up the interest rate by account group, transaction type and category. If not found, use group `DEFAULT` for the same type and category. If that record is also missing, the program abends (app/cbl/CBACT04C.cbl:210-213, app/cbl/CBACT04C.cbl:415-458).
4. If the rate is not zero, monthly interest = category balance x annual rate / 1200 (app/cbl/CBACT04C.cbl:214-216, app/cbl/CBACT04C.cbl:462-468). Each category's result is truncated to cents, not rounded, before it is added to the account total: the field has 2 decimals and the COMPUTE has no ROUNDED (app/cbl/CBACT04C.cbl:167, app/cbl/CBACT04C.cbl:464-467).
5. For each interest amount, write a transaction with type `01`, category `05`, source `System` and description "Int. for a/c". The ID is the PARM date plus a counter (app/cbl/CBACT04C.cbl:470-500).
6. Saving an account means: add total interest to the current balance and set cycle credit and cycle debit to zero (app/cbl/CBACT04C.cbl:350-356).
7. Fees are not implemented: the paragraph says "To be implemented" (app/cbl/CBACT04C.cbl:518-520).

**Unproven or open:** the run date is fixed (Q1). The last account may never be saved, because the end-of-file branch at app/cbl/CBACT04C.cbl:219-220 cannot run once the loop ends (Q8). Category balances are opened input only and never reset (Q10).

### 4.3 COMBTRAN: merge interest into the transaction master

1. Sort `TRANSACT.BKUP(0)` (the latest backup) together with `SYSTRAN(0)` (the latest interest transactions) by transaction ID into `TRANSACT.COMBINED(+1)` (app/jcl/COMBTRAN.jcl:22-37).
2. Load the combined file into `TRANSACT.VSAM.KSDS` with IDCAMS REPRO (app/jcl/COMBTRAN.jcl:41-48).

**Unproven:** the REPRO adds to whatever the KSDS already holds. It expects an empty or non-overlapping master, and nothing links it to the daily backup (Q7).

### 4.4 TRANBKP: back up the transaction master

1. Copy the transaction master to a new generation `TRANSACT.BKUP(+1)` with the REPROC PROC (app/jcl/TRANBKP.jcl:23-33). The control card is `REPRO INFILE(FILEIN) OUTFILE(FILEOUT)` (app/ctl/REPROCT.ctl:15).
2. Delete the transaction master cluster and its alternate index. A return code up to 8 is reset to 0, so "not found" is fine (app/jcl/TRANBKP.jcl:37-45).
3. Redefine an empty transaction master (app/jcl/TRANBKP.jcl:51-68). This step is skipped if any earlier step returned more than 4 (`COND=(4,LT)`, app/jcl/TRANBKP.jcl:51).

**Unproven:** in the daily Control-M folder, OPENFIL follows directly. The master goes back online empty with no alternate index (app/scheduler/CardDemo.controlm:8-20). The README reloads it with COMBTRAN and rebuilds the index with TRANIDX (README.md:227-230) (Q6).

### 4.5 CREASTMT: account statements (CBSTM03A, CBSTM03B)

1. Delete and redefine a work KSDS `TRXFL` (app/jcl/CREASTMT.JCL:22-40).
2. Sort the transaction master by card number and transaction ID, and reshape the record so the card number leads (app/jcl/CREASTMT.JCL:44-55). Load it into TRXFL (app/jcl/CREASTMT.JCL:56-61).
3. Delete the previous run's statement files (app/jcl/CREASTMT.JCL:66-75).
4. Run CBSTM03A to write `STATEMNT.PS` (text) and `STATEMNT.HTML` (app/jcl/CREASTMT.JCL:79-96).
5. The load, delete and statement steps (STEP020, STEP030, STEP040) only run if every earlier step ended with return code 0 (`COND=(0,NE)`, app/jcl/CREASTMT.JCL:56, app/jcl/CREASTMT.JCL:66, app/jcl/CREASTMT.JCL:79). The sort step STEP010 has no such check (app/jcl/CREASTMT.JCL:44).

CBSTM03A writes one statement per card in the cross-reference file. For each card it reads the customer and account, writes the header, lists the card's transactions and prints the total (app/cbl/CBSTM03A.CBL:316-339, app/cbl/CBSTM03A.CBL:416-435). CBSTM03B does the file opens, reads and closes for it (app/cbl/CBSTM03B.CBL:114-228). TXT2PDF1 then converts the text statement to PDF (app/jcl/TXT2PDF1.JCL:21-33).

**Unproven:** transactions are buffered in memory, up to 51 cards with 10 transactions each, with no overflow check (app/cbl/CBSTM03A.CBL:224-233, app/cbl/CBSTM03A.CBL:818-828) (Q14).

### 4.6 TRANREPT: transaction detail report (CBTRN03C)

1. Unload the transaction master to `TRANSACT.BKUP(+1)` (app/jcl/TRANREPT.jcl:23-33).
2. Keep transactions whose processing date falls in a fixed range, 2022-01-01 to 2022-07-06, and sort by card (app/jcl/TRANREPT.jcl:37-55).
3. CBTRN03C reads a start and end date from DATEPARM (app/cbl/CBTRN03C.cbl:166-168, app/jcl/TRANREPT.jcl:73-74). It prints each transaction with type and category descriptions, plus page totals, a subtotal each time the card number changes (named account totals in the code, so two cards on one account get separate subtotals), and a grand total, to `TRANREPT(+1)` (app/cbl/CBTRN03C.cbl:179-187, app/cbl/CBTRN03C.cbl:306-310, app/cbl/CBTRN03C.cbl:170-206, app/jcl/TRANREPT.jcl:80).
4. An unknown card, type or category abends the program (app/cbl/CBTRN03C.cbl:484-512).
5. When the CICS screen CORPT00C submits the PROC version through TD queue `JOBS`, it overrides both the SORT date symbols and DATEPARM with the same range: the current month, the current year, or custom dates entered on the screen (app/cbl/CORPT00C.cbl:94-120, app/cbl/CORPT00C.cbl:212-255, app/cbl/CORPT00C.cbl:220-236, app/cbl/CORPT00C.cbl:515-518, app/proc/TRANREPT.prc:19-78).

**Unproven:** the date check uses `NEXT SENTENCE`, which may leave the loop at the first out-of-range record. The end-of-file branch adds the last amount again and writes no subtotal for the last card (app/cbl/CBTRN03C.cbl:173-178, app/cbl/CBTRN03C.cbl:197-206) (Q15).

## 5. Supporting jobs

| Group | Jobs | What they do |
| :-- | :-- | :-- |
| Reference reloads | ACCTFILE, CARDFILE, CUSTFILE, XREFFILE, TRANFILE, TRANTYPE, TRANCATG, DISCGRP, TCATBALF, DUSRSECJ | Delete, redefine and reload a VSAM master from a flat file. CARDFILE, XREFFILE and TRANFILE also build alternate indexes (for example app/jcl/ACCTFILE.jcl:20-54, app/jcl/XREFFILE.jcl:67-97, app/jcl/TRANFILE.jcl:77-106) |
| Setup | DEFGDGB, DEFGDGD, DALYREJS, REPTFILE, TRANIDX, CBADMCDJ | Define GDG bases (app/jcl/DEFGDGB.jcl:19-59, app/jcl/DALYREJS.jcl:24-28, app/jcl/REPTFILE.jcl:25-28), rebuild the transaction AIX (app/jcl/TRANIDX.jcl:20-49), define CICS resources (app/jcl/CBADMCDJ.jcl:27-30) |
| Print and unload | READACCT, READCARD, READCUST, READXREF, PRTCATBL | Print or unload masters (app/jcl/READACCT.jcl:30-45, app/jcl/PRTCATBL.jcl:27-61) |
| Utilities | CLOSEFIL, OPENFIL, WAITSTEP | See Section 3.4 |
| Not scheduled | CBEXPORT, CBIMPORT, FTPJCL, INTRDRJ1, INTRDRJ2, ESDSRRDS, DEFCUST | Branch-migration export/import (app/jcl/CBEXPORT.jcl:19-43, app/jcl/CBIMPORT.jcl:19-29), FTP and internal-reader demos (app/jcl/FTPJCL.JCL:22-31, app/jcl/INTRDRJ1.JCL:4-18), demo file setups |

Batch programs that no base job runs: CBTRN01C, which reads daily transactions and checks cards and accounts but writes nothing (app/cbl/CBTRN01C.cbl:154-200).

## 6. Dataset flow

| Dataset | Written by | Read by |
| :-- | :-- | :-- |
| DALYTRAN.PS | Outside the batch (README.md:139) | POSTTRAN (app/jcl/POSTTRAN.jcl:30) |
| TRANSACT.VSAM.KSDS | POSTTRAN (app/jcl/POSTTRAN.jcl:28); recreated empty by TRANBKP (app/jcl/TRANBKP.jcl:51-53); reloaded by COMBTRAN (app/jcl/COMBTRAN.jcl:45-48); online add and bill payment (app/cbl/COTRN02C.cbl:1-5, app/cbl/COBIL00C.cbl:510-519) | TRANBKP, CREASTMT, TRANREPT (app/jcl/TRANBKP.jcl:26, app/jcl/CREASTMT.JCL:45) |
| ACCTDATA.VSAM.KSDS | POSTTRAN, INTCALC (update in place); online bill payment (app/cbl/COBIL00C.cbl:377-385) | CREASTMT, READACCT (app/jcl/CREASTMT.JCL:85, app/jcl/READACCT.jcl:35-36) |
| TCATBALF.VSAM.KSDS | POSTTRAN (update), TCATBALF reload | INTCALC, PRTCATBL (app/jcl/INTCALC.jcl:27-28, app/jcl/PRTCATBL.jcl:32-33) |
| DISCGRP.VSAM.KSDS | DISCGRP reload (app/jcl/DISCGRP.jcl:20-54) | INTCALC (app/jcl/INTCALC.jcl:35-36) |
| SYSTRAN GDG | INTCALC (+1) (app/jcl/INTCALC.jcl:37-41) | COMBTRAN (0) (app/jcl/COMBTRAN.jcl:25-26) |
| TRANSACT.BKUP GDG (5 generations kept, oldest scratched, app/jcl/DEFGDGB.jcl:24-28; every report run uses one) | TRANBKP (+1), TRANREPT (+1) (app/jcl/TRANBKP.jcl:29-33, app/jcl/TRANREPT.jcl:33, app/proc/TRANREPT.prc:31) | COMBTRAN (0) (app/jcl/COMBTRAN.jcl:23-24) |
| DALYREJS GDG | POSTTRAN (+1) | No job (Q12) |
| STATEMNT.PS / .HTML | CREASTMT (app/jcl/CREASTMT.JCL:87-96) | TXT2PDF1 reads the text file (app/jcl/TXT2PDF1.JCL:33); HTML has no reader (Q19) |

## 7. Failure, rerun and restart

| Job | What happens on failure | Safe to rerun? |
| :-- | :-- | :-- |
| POSTTRAN | Abends on file errors (app/cbl/CBTRN02C.cbl:707-711). RC 4 when records were rejected (app/cbl/CBTRN02C.cbl:229-231) | **No, unproven.** Balances already posted would be posted again. No checkpoint (Q13) |
| INTCALC | Abends on file errors (app/cbl/CBACT04C.cbl:628-632) | **No, unproven.** Interest is added in place; a rerun double-charges (app/cbl/CBACT04C.cbl:350-356) (Q13). Control-M still sets a rerun limit of 5 (app/scheduler/CardDemo.controlm:69) |
| TRANBKP | STEP05 has no COND, so it deletes the master even when the backup step STEP05R ended with a non-zero return code without abending. STEP10 is then skipped only if a step returned more than 4. The job can end with no good backup and no master (app/jcl/TRANBKP.jcl:23-51) | **Unproven.** A rerun after STEP05 backs up an empty or missing file into a new generation (app/jcl/TRANBKP.jcl:23-45) (Q13) |
| COMBTRAN | The load step has no COND, so it runs even if the SORT step ended with an error without abending (app/jcl/COMBTRAN.jcl:41) | **Unproven.** Depends on the master being empty (Q7). Because INTCALC restarts its ID counter and uses a fixed PARM date, a second interest run makes the same transaction IDs, which would be duplicate keys if the backup already holds them (app/cbl/CBACT04C.cbl:473-480) (Q1) |
| CREASTMT | Load, delete and statement steps skipped on any earlier non-zero return code (app/jcl/CREASTMT.JCL:56-79) | Likely yes: it deletes and recreates its own outputs (app/jcl/CREASTMT.JCL:22-40, app/jcl/CREASTMT.JCL:66-75) |
| Reference reloads | Delete with RC up to 8 reset to 0 (app/jcl/ACCTFILE.jcl:22-27) | Yes by design: delete, define, reload |

## 8. Requirements summary for modernization

- R1. Post daily transactions with the four validation rules and reject codes in Section 4.1, and report the count of records read (posted plus rejected) and the count rejected (app/cbl/CBTRN02C.cbl:205-215, app/cbl/CBTRN02C.cbl:227-228).
- R2. Keep account balances, cycle credit and debit, and per-category balances in step with every posted transaction (app/cbl/CBTRN02C.cbl:467-552).
- R3. Charge monthly interest per category balance as balance x rate / 1200, truncated to cents per category, with a DEFAULT rate group fallback, and record each charge as a System transaction (app/cbl/CBACT04C.cbl:415-500).
- R4. Reset cycle credit and debit for every account INTCALC saves, whether or not it charged interest (app/cbl/CBACT04C.cbl:350-356).
- R5. Back up the transaction master before rebuilding it, and keep backups as generations (app/jcl/TRANBKP.jcl:23-33).
- R6. Produce one statement per card in text and HTML (app/jcl/CREASTMT.JCL:79-96).
- R7. Produce the transaction report for a user-supplied date range (app/cbl/CORPT00C.cbl:220-236).
- R8. Keep online users off the shared files while batch updates them (app/jcl/CLOSEFIL.jcl:22-30).

## 9. Open questions

Each question lists who can answer it and the evidence behind it.

1. **INTCALC run date.** The PARM is fixed at `2022071800` and becomes the prefix of every interest transaction ID. How is the cycle date set in production? (Scheduler owner. app/jcl/INTCALC.jcl:22, app/cbl/CBACT04C.cbl:476-480)
2. **TRANREPT dates.** Submitted from CICS, the job gets one range in both the SORT filter and DATEPARM. Run as standalone JCL, the SORT filter dates are fixed in the JCL, while CBTRN03C reads its range from dataset AWS.M2.CARDDEMO.DATEPARM, so the two can disagree. Is the standalone JCL used in production, and who maintains DATEPARM? (Application owner. app/jcl/TRANREPT.jcl:43-47, app/jcl/TRANREPT.jcl:73-74, app/cbl/CORPT00C.cbl:94-120)
3. **System of record.** Control-M and CA 7 schedule different jobs. Which export reflects production, or do both run? (Scheduler owner. Section 3.3)
4. **POSTTRAN trigger.** POSTTRAN is only scheduled after the optional IMS job CBPAUP0J. The repo's manual script submits TRANBKP then POSTTRAN without it, but it first reloads the account and category balance files from flat files, so it is a test reset, not a posting retry (scripts/run_posting.sh:16-20). What triggers POSTTRAN in a base-only install? (Scheduler owner. app/scheduler/CardDemo.ca7:43-70, scripts/run_posting.sh:22-26)
5. **Empty master before posting.** CBTRN02C opens the transaction master OUTPUT. Must it be empty when POSTTRAN starts, and which job guarantees that in production? The README and the manual script both run TRANBKP first. (Application owner. app/cbl/CBTRN02C.cbl:256, README.md:218-225, scripts/run_posting.sh:22-26)
6. **Daily backup leaves the master empty.** After the daily TRANBKP, OPENFIL reopens an empty master with no AIX. Is that intended, and what reloads it? (Application owner. app/jcl/TRANBKP.jcl:37-53, app/scheduler/CardDemo.controlm:8-20)
7. **Monthly vs. daily order.** COMBTRAN reads the latest TRANSACT.BKUP generation and appends to the master, but no condition links the monthly folder to the daily one. TRANREPT, including runs submitted from CICS, also writes a new TRANSACT.BKUP generation, so the latest one may be a report unload instead of the daily backup. What orders them at month end? (Scheduler owner. app/jcl/COMBTRAN.jcl:22-48, app/scheduler/CardDemo.controlm:64-87, app/jcl/TRANREPT.jcl:23-33, app/proc/TRANREPT.prc:21-31)
8. **Last account in INTCALC.** The end-of-file branch that saves the last account cannot run. Does the last account get its interest? (Test team. app/cbl/CBACT04C.cbl:188-222)
9. **Fees.** Fee calculation is a stub. Are fees in scope for the modernized system? (Business analyst. app/cbl/CBACT04C.cbl:518-520)
10. **Category balance reset.** INTCALC reads category balances but never resets them, and POSTTRAN keeps adding to them. Only a full TCATBALF reload from its flat file replaces them. When should they reset, and is that reload the intended reset? (Business analyst. app/jcl/TCATBALF.jcl:22-61) (Business analyst. app/cbl/CBACT04C.cbl:236, app/cbl/CBTRN02C.cbl:526-528)
11. **Reason 109.** A failed account rewrite still posts the transaction and the category balance. Should it reject instead? (Business analyst. app/cbl/CBTRN02C.cbl:440-442, app/cbl/CBTRN02C.cbl:554-559)
12. **Rejects.** Nothing reads DALYREJS, and POSTTRAN ends with RC 4 when there are rejects. Who works the rejects, and how does the scheduler treat RC 4? (Operations. app/jcl/POSTTRAN.jcl:34-38, app/cbl/CBTRN02C.cbl:229-231)
13. **Rerun procedures.** What is the documented rerun or restore procedure for POSTTRAN, INTCALC and TRANBKP? (Operations. Section 7)
14. **Statement volumes.** CBSTM03A holds at most 51 cards x 10 transactions in memory. What are real volumes, and what should happen above them? (Application owner. app/cbl/CBSTM03A.CBL:224-233)
15. **Report logic.** Does `NEXT SENTENCE` end the report early, is the last amount counted twice, and should the last card get a subtotal? (Test team. app/cbl/CBTRN03C.cbl:173-178, app/cbl/CBTRN03C.cbl:197-203)
16. **Input feeds.** DALYTRAN.PS and the reference flat files (TCATBALF.PS, TRANCATG.PS, TRANTYPE.PS, DISCGRP.PS) are written by no base job. When the optional Db2 module runs, its TRANEXTR job writes `&HLQ..TRANTYPE.PS` and `&HLQ..TRANCATG.PS` from Db2 (app/app-transaction-type-db2/jcl/TRANEXTR.jcl:72-73, app/app-transaction-type-db2/jcl/TRANEXTR.jcl:102-103). Where do the files come from in a base-only install, and when do they arrive? (Interface owner. app/jcl/POSTTRAN.jcl:30, app/jcl/TCATBALF.jcl:56, app/jcl/DISCGRP.jcl:56, app/jcl/TRANTYPE.jcl:56-57)
17. **Monthly calendar.** The monthly folder states no days. Which calendar day does it run? (Scheduler owner. app/scheduler/CardDemo.controlm:64-69)
18. **Disclosure refresh trigger.** It waits on the optional Db2 job MNTTRDB2. What triggers it without Db2? (Scheduler owner. app/scheduler/CardDemo.controlm:26-33)
19. **Output consumers.** Who uses STATEMNT.HTML, TCATBALF.REPT and the READACCT unload files? (Business owner. app/jcl/CREASTMT.JCL:92-96, app/jcl/PRTCATBL.jcl:59-61, app/jcl/READACCT.jcl:37-45)
20. **CBIMPORT.** The program opens DD CARDOUT, which its JCL does not allocate. Is the job unfinished? (Application owner. app/cbl/CBIMPORT.cbl:63, app/jcl/CBIMPORT.jcl:22)
21. **Numeric size limits.** The over-limit check, the category balances and the interest amounts use 9-digit dollar fields with no size check, while account limits and balances hold 10 digits. Amounts of $1 billion or more would lose their top digit, so an over-limit transaction could pass, a category balance could wrap, and interest could post as a wrong amount. Account balances themselves (10 digits) are also updated with no size check by posting and interest. Are such values possible, and should the new system reject them? (Business analyst. app/cbl/CBTRN02C.cbl:187, app/cbl/CBTRN02C.cbl:403-412, app/cbl/CBTRN02C.cbl:526-528, app/cpy/CVTRA01Y.cpy:9, app/cbl/CBACT04C.cbl:167-168, app/cbl/CBACT04C.cbl:462-466, app/cpy/CVACT01Y.cpy:7-14, app/cbl/CBTRN02C.cbl:547, app/cbl/CBACT04C.cbl:352)

## 10. Scanner results and limits

Final base-only run (`mftb 0.2.3`): 31 programs, 38 JCL jobs, 2 PROCs, 6 schedule tables. All 71 artifact descriptions and 7 schedule summaries are written, and `descriptions --check --strict` passes. The findings ledger has 194 open findings (4 high, 116 medium, 74 info) and 8 closed. The 4 high findings are the CBIMPORT missing DD (Q20) plus three environment questions (topology, masking, test LPAR) that this document does not cover.

Scanner limits found during review (to report to the toolbox, not CardDemo issues):
- The second, unnamed DD of a concatenation is not followed, so `SYSTRAN` looked unconsumed until it was closed by hand (app/jcl/COMBTRAN.jcl:23-26).
- REPROC's control member is reported as outside the store even though `app/ctl/REPROCT.ctl` was scanned. It was closed by hand (app/ctl/REPROCT.ctl:15).
- In the optional module, symbolic dataset names like `&HLQ..TRANTYPE.PS` were read as temporary datasets. This does not affect the base scope.
