# CBACT04C business rules

Interest calculator (job `INTCALC`, `app/jcl/INTCALC.jcl:22`, `PARM='2022071800'`). Reads the transaction
category balance file (TCATBAL) in key order, computes monthly interest per category balance using the
disclosure group rate, writes one interest transaction per category, and adds the account's total interest
to its balance while resetting the cycle totals.

## Business rules

### Flow

| Paragraph | Rule | Source |
|---|---|---|
| (entry) | Receives `EXTERNAL-PARMS`: PARM-LENGTH `S9(04) COMP` and PARM-DATE `X(10)` (the JCL PARM). PARM-DATE is used only as the transaction-id prefix. | L176-180 |
| 0000-TCATBALF-OPEN, 0100-XREFFILE-OPEN, 0200-DISCGRP-OPEN, 0300-ACCTFILE-OPEN, 0400-TRANFILE-OPEN | Opens TCATBAL INPUT (sequential), XREF INPUT (random, alternate key FD-XREF-ACCT-ID), DISCGRP INPUT (random), ACCTFILE I-O (random), TRANSACT OUTPUT (sequential, new file). Status other than `00` abends. | L182-186, L234-323 |
| 1000-TCATBALF-GET-NEXT | Sequential read in TRAN-CAT-KEY order (account id, type, category). `10` = end of file; other non-`00` status displays `ERROR READING TRANSACTION CATEGORY FILE` and abends. Each record read is counted (WS-RECORD-COUNT `9(09)`) and DISPLAYed. | L325-348, L190-193 |
| (entry) | Control break on TRANCAT-ACCT-ID: when the account changes, the previous account is updated first (not on the first record), the running total WS-TOTAL-INT is reset to 0, then the new account is read from ACCTFILE and its card from XREF. | L194-206 |
| (entry) | For every category record: build the disclosure key (ACCT-GROUP-ID, TRANCAT-CD, TRANCAT-TYPE-CD), get the rate, and only when `DIS-INT-RATE NOT = 0` compute interest and fees. A zero rate produces no transaction and adds nothing. | L210-217 |
| (entry) | **Source defect: the last account is never rewritten.** The ELSE that performs 1050-UPDATE-ACCOUNT belongs to the outer `IF END-OF-FILE = 'N'` (L189); END-OF-FILE is set inside the inner branch, and `PERFORM UNTIL` (test before) then exits without running the ELSE. The last account's interest transactions are written, but its balance and cycle totals are left unchanged (prior-work-lessons L20: keep for parity). | L188-222 |
| (entry) | Closes the five files and ends with GOBACK; RETURN-CODE is never set, so a normal run ends RC 0. | L224-232 |

### Lookups (all missing data abends, nothing is skipped)

| Paragraph | Rule | Message | Source |
|---|---|---|---|
| 1100-GET-ACCT-DATA | READ ACCTFILE by FD-ACCT-ID = TRANCAT-ACCT-ID. INVALID KEY displays the message and the id, then status `23` fails the `00` test and the program abends. | `ACCOUNT NOT FOUND: ` | L372-391 |
| 1110-GET-XREF-DATA | READ XREF by the alternate key FD-XREF-ACCT-ID. Not found displays the message and abends the same way. Read failure: `ERROR READING XREF FILE`. | `ACCOUNT NOT FOUND: ` | L393-413 |
| 1200-GET-INTEREST-RATE | READ DISCGRP by group id + type + category. Status `00` or `23` is accepted; on `23` it displays both messages and retries with group id `DEFAULT` (same type and category). | `DISCLOSURE GROUP RECORD MISSING` | L415-441 |
| 1200-A-GET-DEFAULT-INT-RATE | READ DISCGRP with group `DEFAULT`. Anything but `00` displays `ERROR READING DEFAULT DISCLOSURE GROUP` and abends. | `ERROR READING DEFAULT DISCLOSURE GROUP` | L443-460 |

### Interest arithmetic

| Paragraph | Rule | Source |
|---|---|---|
| 1300-COMPUTE-INTEREST | `WS-MONTHLY-INT = ( TRAN-CAT-BAL * DIS-INT-RATE) / 1200`. Receiving field `S9(09)V99` (L168); TRAN-CAT-BAL `S9(09)V99` (`app/cpy/CVTRA01Y.cpy:9`); DIS-INT-RATE `S9(04)V99`, an annual percentage (`app/cpy/CVTRA02Y.cpy:9`). **No ROUNDED**: the result is truncated to 2 decimals toward zero (e.g. 1000.00 x 15.00 / 1200 = 12.50; 999.99 x 17.50 / 1200 = 14.583... -> 14.58; a negative balance gives a negative interest truncated toward zero). No ON SIZE ERROR. | L462-468 |
| 1300-COMPUTE-INTEREST | `ADD WS-MONTHLY-INT TO WS-TOTAL-INT` (`S9(09)V99`, L169): the account total is the sum of the already-truncated per-category amounts. | L467 |
| 1400-COMPUTE-FEES | Empty (`To be implemented`): no fees are charged. | L518-520 |
| 1050-UPDATE-ACCOUNT | `ADD WS-TOTAL-INT TO ACCT-CURR-BAL` (`S9(10)V99`), set ACCT-CURR-CYC-CREDIT and ACCT-CURR-CYC-DEBIT to 0, REWRITE the account read by 1100. REWRITE status not `00` displays `ERROR RE-WRITING ACCOUNT FILE` and abends. Called only from the account-change branch, so it rewrites the previous account (even when its total interest is 0); the last account is never rewritten (see (entry)). | L350-370 |

- **Assumption:** prior-work-lessons states the interest is computed with intermediate precision and then truncated; the port must use exact decimal (scale 2, RoundingMode.DOWN) rather than floating point.

### Interest transaction

| Paragraph | Field | Value | Source |
|---|---|---|---|
| 1300-B-WRITE-TX | TRAN-ID `X(16)` | PARM-DATE (10 chars) followed by WS-TRANID-SUFFIX `9(06)`, a counter incremented per transaction for the whole run (not per account), e.g. `2022071800000001`. | L474-480, L173 |
| 1300-B-WRITE-TX | TRAN-TYPE-CD / TRAN-CAT-CD / TRAN-SOURCE | `01` / `05` / `System` | L482-484 |
| 1300-B-WRITE-TX | TRAN-DESC `X(100)` | `Int. for a/c ` followed by the 11-digit ACCT-ID (leading zeros kept) | L485-489 |
| 1300-B-WRITE-TX | TRAN-AMT | WS-MONTHLY-INT | L490 |
| 1300-B-WRITE-TX | Merchant fields | id 0, name/city/zip spaces | L491-494 |
| 1300-B-WRITE-TX | TRAN-CARD-NUM | XREF-CARD-NUM from 1110-GET-XREF-DATA | L495 |
| 1300-B-WRITE-TX, Z-GET-DB2-FORMAT-TIMESTAMP | TRAN-ORIG-TS and TRAN-PROC-TS | Both the current timestamp `YYYY-MM-DD-HH.MM.SS.hh0000` | L496-498, L613-626 |
| 1300-B-WRITE-TX | WRITE | Status not `00` displays `ERROR WRITING TRANSACTION RECORD` and abends. | L500-516 |

- The XREF account-id alternate index is NONUNIQUEKEY (`app/jcl/XREFFILE.jcl:72-75`). For an account with several cards the keyed READ returns status `02`, which 1110-GET-XREF-DATA treats as an error and abends (`app/cbl/CBACT04C.cbl:393-411`). Interest works only for accounts with one card.

### Abend and return code

| Paragraph | Rule | Source |
|---|---|---|
| 9999-ABEND-PROGRAM | `ABENDING PROGRAM`, ABCODE 999, `CALL 'CEE3ABD'`: user abend U999, no files closed. | L628-632 |
| 9910-DISPLAY-IO-STATUS | `FILE STATUS IS: NNNN` + status (VSAM extended status decoded as in other batch programs). | L635-646 |
| 9000-TCATBALF-CLOSE, 9100-XREFFILE-CLOSE, 9200-DISCGRP-CLOSE, 9300-ACCTFILE-CLOSE, 9400-TRANFILE-CLOSE | CLOSE; status not `00` abends. | L522-611 |

- RC 0 on success, U999 on any I/O error or missing account / xref / default rate.
- With an empty TCATBAL no account is read or rewritten and no transaction is written (the 1050 ELSE branch is unreachable, L188-222).
- Rerunning charges the same balances again: TCATBAL is opened INPUT only and nothing marks it processed (L236).

<!-- BEGIN GENERATED SOURCE FACTS: do not edit below this line -->

## Source facts

Generated by `scripts/business_rules/source_facts.py` from `app/cbl/CBACT04C.cbl` (652 lines, batch). `Lnnn` is a line of `app/cbl/CBACT04C.cbl`; other citations name their file. Do not edit by hand.

Copybooks: CVTRA01Y (L97), CVACT03Y (L102), CVTRA02Y (L107), CVACT01Y (L112), CVTRA05Y (L117)

#### Paragraphs

| Paragraph | Lines | Performs / GO TO | Performed by |
|---|---|---|---|
| (PROCEDURE DIVISION entry) | L180-232 | 0000-TCATBALF-OPEN, 0100-XREFFILE-OPEN, 0200-DISCGRP-OPEN, 0300-ACCTFILE-OPEN, 0400-TRANFILE-OPEN, 1000-TCATBALF-GET-NEXT, 1050-UPDATE-ACCOUNT, 1100-GET-ACCT-DATA, 1110-GET-XREF-DATA, 1200-GET-INTEREST-RATE, 1300-COMPUTE-INTEREST, 1400-COMPUTE-FEES, 9000-TCATBALF-CLOSE, 9100-XREFFILE-CLOSE, 9200-DISCGRP-CLOSE, 9300-ACCTFILE-CLOSE, 9400-TRANFILE-CLOSE | - |
| 0000-TCATBALF-OPEN | L234-250 | 9910-DISPLAY-IO-STATUS, 9999-ABEND-PROGRAM | (PROCEDURE DIVISION entry) |
| 0100-XREFFILE-OPEN | L252-268 | 9910-DISPLAY-IO-STATUS, 9999-ABEND-PROGRAM | (PROCEDURE DIVISION entry) |
| 0200-DISCGRP-OPEN | L270-286 | 9910-DISPLAY-IO-STATUS, 9999-ABEND-PROGRAM | (PROCEDURE DIVISION entry) |
| 0300-ACCTFILE-OPEN | L289-305 | 9910-DISPLAY-IO-STATUS, 9999-ABEND-PROGRAM | (PROCEDURE DIVISION entry) |
| 0400-TRANFILE-OPEN | L307-323 | 9910-DISPLAY-IO-STATUS, 9999-ABEND-PROGRAM | (PROCEDURE DIVISION entry) |
| 1000-TCATBALF-GET-NEXT | L325-348 | 9910-DISPLAY-IO-STATUS, 9999-ABEND-PROGRAM | (PROCEDURE DIVISION entry) |
| 1050-UPDATE-ACCOUNT | L350-370 | 9910-DISPLAY-IO-STATUS, 9999-ABEND-PROGRAM | (PROCEDURE DIVISION entry) |
| 1100-GET-ACCT-DATA | L372-391 | 9910-DISPLAY-IO-STATUS, 9999-ABEND-PROGRAM | (PROCEDURE DIVISION entry) |
| 1110-GET-XREF-DATA | L393-413 | 9910-DISPLAY-IO-STATUS, 9999-ABEND-PROGRAM | (PROCEDURE DIVISION entry) |
| 1200-GET-INTEREST-RATE | L415-440 | 9910-DISPLAY-IO-STATUS, 9999-ABEND-PROGRAM, 1200-A-GET-DEFAULT-INT-RATE | (PROCEDURE DIVISION entry) |
| 1200-A-GET-DEFAULT-INT-RATE | L443-460 | 9910-DISPLAY-IO-STATUS, 9999-ABEND-PROGRAM | 1200-GET-INTEREST-RATE |
| 1300-COMPUTE-INTEREST | L462-470 | 1300-B-WRITE-TX | (PROCEDURE DIVISION entry) |
| 1300-B-WRITE-TX | L473-515 | Z-GET-DB2-FORMAT-TIMESTAMP, 9910-DISPLAY-IO-STATUS, 9999-ABEND-PROGRAM | 1300-COMPUTE-INTEREST |
| 1400-COMPUTE-FEES | L518-520 | - | (PROCEDURE DIVISION entry) |
| 9000-TCATBALF-CLOSE | L522-538 | 9910-DISPLAY-IO-STATUS, 9999-ABEND-PROGRAM | (PROCEDURE DIVISION entry) |
| 9100-XREFFILE-CLOSE | L541-557 | 9910-DISPLAY-IO-STATUS, 9999-ABEND-PROGRAM | (PROCEDURE DIVISION entry) |
| 9200-DISCGRP-CLOSE | L559-575 | 9910-DISPLAY-IO-STATUS, 9999-ABEND-PROGRAM | (PROCEDURE DIVISION entry) |
| 9300-ACCTFILE-CLOSE | L577-593 | 9910-DISPLAY-IO-STATUS, 9999-ABEND-PROGRAM | (PROCEDURE DIVISION entry) |
| 9400-TRANFILE-CLOSE | L595-611 | 9910-DISPLAY-IO-STATUS, 9999-ABEND-PROGRAM | (PROCEDURE DIVISION entry) |
| Z-GET-DB2-FORMAT-TIMESTAMP | L613-626 | - | 1300-B-WRITE-TX |
| 9999-ABEND-PROGRAM | L628-632 | - | 0000-TCATBALF-OPEN, 0100-XREFFILE-OPEN, 0200-DISCGRP-OPEN, 0300-ACCTFILE-OPEN, 0400-TRANFILE-OPEN, 1000-TCATBALF-GET-NEXT, 1050-UPDATE-ACCOUNT, 1100-GET-ACCT-DATA, 1110-GET-XREF-DATA, 1200-GET-INTEREST-RATE, 1200-A-GET-DEFAULT-INT-RATE, 1300-B-WRITE-TX, 9000-TCATBALF-CLOSE, 9100-XREFFILE-CLOSE, 9200-DISCGRP-CLOSE, 9300-ACCTFILE-CLOSE, 9400-TRANFILE-CLOSE |
| 9910-DISPLAY-IO-STATUS | L635-648 | - | 0000-TCATBALF-OPEN, 0100-XREFFILE-OPEN, 0200-DISCGRP-OPEN, 0300-ACCTFILE-OPEN, 0400-TRANFILE-OPEN, 1000-TCATBALF-GET-NEXT, 1050-UPDATE-ACCOUNT, 1100-GET-ACCT-DATA, 1110-GET-XREF-DATA, 1200-GET-INTEREST-RATE, 1200-A-GET-DEFAULT-INT-RATE, 1300-B-WRITE-TX, 9000-TCATBALF-CLOSE, 9100-XREFFILE-CLOSE, 9200-DISCGRP-CLOSE, 9300-ACCTFILE-CLOSE, 9400-TRANFILE-CLOSE |

#### DISPLAY statements

| Line | Paragraph | Operands |
|---|---|---|
| L181 | (PROCEDURE DIVISION entry) | `'START OF EXECUTION OF PROGRAM CBACT04C'` |
| L193 | (PROCEDURE DIVISION entry) | `TRAN-CAT-BAL-RECORD` |
| L230 | (PROCEDURE DIVISION entry) | `'END OF EXECUTION OF PROGRAM CBACT04C'` |
| L245 | 0000-TCATBALF-OPEN | `'ERROR OPENING TRANSACTION CATEGORY BALANCE'` |
| L263 | 0100-XREFFILE-OPEN | `'ERROR OPENING CROSS REF FILE' XREFFILE-STATUS` |
| L281 | 0200-DISCGRP-OPEN | `'ERROR OPENING DALY REJECTS FILE'` |
| L300 | 0300-ACCTFILE-OPEN | `'ERROR OPENING ACCOUNT MASTER FILE'` |
| L318 | 0400-TRANFILE-OPEN | `'ERROR OPENING TRANSACTION FILE'` |
| L342 | 1000-TCATBALF-GET-NEXT | `'ERROR READING TRANSACTION CATEGORY FILE'` |
| L365 | 1050-UPDATE-ACCOUNT | `'ERROR RE-WRITING ACCOUNT FILE'` |
| L375 | 1100-GET-ACCT-DATA | `'ACCOUNT NOT FOUND: ' FD-ACCT-ID` |
| L386 | 1100-GET-ACCT-DATA | `'ERROR READING ACCOUNT FILE'` |
| L397 | 1110-GET-XREF-DATA | `'ACCOUNT NOT FOUND: ' FD-XREF-ACCT-ID` |
| L408 | 1110-GET-XREF-DATA | `'ERROR READING XREF FILE'` |
| L418 | 1200-GET-INTEREST-RATE | `'DISCLOSURE GROUP RECORD MISSING'` |
| L419 | 1200-GET-INTEREST-RATE | `'TRY WITH DEFAULT GROUP CODE'` |
| L431 | 1200-GET-INTEREST-RATE | `'ERROR READING DISCLOSURE GROUP FILE'` |
| L455 | 1200-A-GET-DEFAULT-INT-RATE | `'ERROR READING DEFAULT DISCLOSURE GROUP'` |
| L510 | 1300-B-WRITE-TX | `'ERROR WRITING TRANSACTION RECORD'` |
| L533 | 9000-TCATBALF-CLOSE | `'ERROR CLOSING TRANSACTION BALANCE FILE'` |
| L552 | 9100-XREFFILE-CLOSE | `'ERROR CLOSING CROSS REF FILE'` |
| L570 | 9200-DISCGRP-CLOSE | `'ERROR CLOSING DISCLOSURE GROUP FILE'` |
| L588 | 9300-ACCTFILE-CLOSE | `'ERROR CLOSING ACCOUNT FILE'` |
| L606 | 9400-TRANFILE-CLOSE | `'ERROR CLOSING TRANSACTION FILE'` |
| L629 | 9999-ABEND-PROGRAM | `'ABENDING PROGRAM'` |
| L642 | 9910-DISPLAY-IO-STATUS | `'FILE STATUS IS: NNNN' IO-STATUS-04` |
| L646 | 9910-DISPLAY-IO-STATUS | `'FILE STATUS IS: NNNN' IO-STATUS-04` |

#### File definitions (SELECT)

| File | Line | DD | Organization | Access | Record key | Alt key | Status |
|---|---|---|---|---|---|---|---|
| TCATBAL-FILE | L28 | TCATBALF | INDEXED | SEQUENTIAL | FD-TRAN-CAT-KEY | - | TCATBALF-STATUS |
| XREF-FILE | L34 | XREFFILE | INDEXED | RANDOM | FD-XREF-CARD-NUM | FD-XREF-ACCT-ID | XREFFILE-STATUS |
| ACCOUNT-FILE | L41 | ACCTFILE | INDEXED | RANDOM | FD-ACCT-ID | - | ACCTFILE-STATUS |
| DISCGRP-FILE | L47 | DISCGRP | INDEXED | RANDOM | FD-DISCGRP-KEY | - | DISCGRP-STATUS |
| TRANSACT-FILE | L53 | TRANSACT | SEQUENTIAL | SEQUENTIAL | - | - | TRANFILE-STATUS |

#### File I/O

| Line | Paragraph | Operation | File / dataset | Key (RIDFLD) | Record | Options | RESP |
|---|---|---|---|---|---|---|---|
| L236 | 0000-TCATBALF-OPEN | OPEN INPUT | TCATBAL-FILE | - | - | - | - |
| L254 | 0100-XREFFILE-OPEN | OPEN INPUT | XREF-FILE | - | - | - | - |
| L272 | 0200-DISCGRP-OPEN | OPEN INPUT | DISCGRP-FILE | - | - | - | - |
| L291 | 0300-ACCTFILE-OPEN | OPEN I-O | ACCOUNT-FILE | - | - | - | - |
| L309 | 0400-TRANFILE-OPEN | OPEN OUTPUT | TRANSACT-FILE | - | - | - | - |
| L326 | 1000-TCATBALF-GET-NEXT | READ | TCATBAL-FILE | - | TRAN-CAT-BAL-RECORD | - | - |
| L356 | 1050-UPDATE-ACCOUNT | REWRITE | ACCOUNT-FILE | FD-ACCT-ID | ACCOUNT-RECORD | - | - |
| L373 | 1100-GET-ACCT-DATA | READ | ACCOUNT-FILE | FD-ACCT-ID | ACCOUNT-RECORD | - | - |
| L394 | 1110-GET-XREF-DATA | READ | XREF-FILE | FD-XREF-ACCT-ID | CARD-XREF-RECORD | - | - |
| L416 | 1200-GET-INTEREST-RATE | READ | DISCGRP-FILE | FD-DISCGRP-KEY | DIS-GROUP-RECORD | - | - |
| L444 | 1200-A-GET-DEFAULT-INT-RATE | READ | DISCGRP-FILE | FD-DISCGRP-KEY | DIS-GROUP-RECORD | - | - |
| L500 | 1300-B-WRITE-TX | WRITE | TRANSACT-FILE | - | TRAN-RECORD | - | - |
| L524 | 9000-TCATBALF-CLOSE | CLOSE | TCATBAL-FILE | - | - | - | - |
| L543 | 9100-XREFFILE-CLOSE | CLOSE | XREF-FILE | - | - | - | - |
| L561 | 9200-DISCGRP-CLOSE | CLOSE | DISCGRP-FILE | - | - | - | - |
| L579 | 9300-ACCTFILE-CLOSE | CLOSE | ACCOUNT-FILE | - | - | - | - |
| L597 | 9400-TRANFILE-CLOSE | CLOSE | TRANSACT-FILE | - | - | - | - |

#### Arithmetic

| Line | Paragraph | Statement | Receiving field: PIC | ROUNDED | ON SIZE ERROR |
|---|---|---|---|---|---|
| L192 | (PROCEDURE DIVISION entry) | `ADD 1 TO WS-RECORD-COUNT` | WS-RECORD-COUNT: 9(09) | no | no |
| L352 | 1050-UPDATE-ACCOUNT | `ADD WS-TOTAL-INT TO ACCT-CURR-BAL` | ACCT-CURR-BAL: S9(10)V99 | no | no |
| L464 | 1300-COMPUTE-INTEREST | `COMPUTE WS-MONTHLY-INT = ( TRAN-CAT-BAL * DIS-INT-RATE ) / 1200` | WS-MONTHLY-INT: S9(09)V99 | no | no |
| L467 | 1300-COMPUTE-INTEREST | `ADD WS-MONTHLY-INT TO WS-TOTAL-INT` | WS-TOTAL-INT: S9(09)V99 | no | no |
| L474 | 1300-B-WRITE-TX | `ADD 1 TO WS-TRANID-SUFFIX` | WS-TRANID-SUFFIX: 9(06) | no | no |

#### Calls, abend and return-code handling

| Line | Paragraph | Statement |
|---|---|---|
| L232 | (PROCEDURE DIVISION entry) | `GOBACK` |
| L631 | 9999-ABEND-PROGRAM | `MOVE 999 TO ABCODE` |
| L632 | 9999-ABEND-PROGRAM | `CALL 'CEE3ABD' USING ABCODE TIMING` |
