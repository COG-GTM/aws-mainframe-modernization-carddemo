# COTRN02C business rules

Add transaction (transaction `CT02`, program `COTRN02C`, L36-37; mapset `COTRN02` map `COTRN2A`). Validates a manually keyed
transaction and WRITEs it straight to TRANSACT (`TRANSACT`, L39). Card/account resolved via CCXREF (`CCXREF  `, L41) or the
account AIX CXACAIX (`CXACAIX `, L42). `ACCTDAT ` is declared (L40) but never read: **no balance, limit or status check and no
account update**.

## Business rules

| Paragraph | Rule | Message | Source |
|---|---|---|---|
| MAIN-PARA | No commarea: XCTL to `COSGN00C`. First entry: if a card was passed in CDEMO-CT02-TRN-SELECTED it is put in the card field and processed. | - | L115-130 |
| MAIN-PARA | ENTER processes; PF3 returns to CDEMO-FROM-PROGRAM (default `COMEN01C`); PF4 clears; PF5 copies the last transaction's data; other keys: | `Invalid key pressed. Please see below...` (app/cpy/CSMSG01Y.cpy:20-21) | L132-152 |
| MAIN-PARA | `RETURN TRANSID('CT02')` with the commarea. | - | L156-160 |
| PROCESS-ENTER-KEY | Key fields, then data fields; then confirm `Y`/`y` adds; `N`/`n`/blank: | `Confirm to add this transaction...` | L164-181 |
| PROCESS-ENTER-KEY | Other confirm value: | `Invalid value. Valid values are (Y/N)...` | L182-188 |
| VALIDATE-INPUT-KEY-FIELDS | Account id given: must be NUMERIC, else `Account ID must be Numeric...`; `NUMVAL` into `9(11)`, read CXACAIX, card number filled from xref. | `Account ID must be Numeric...` | L195-209 |
| VALIDATE-INPUT-KEY-FIELDS | Else card given: NUMERIC, `NUMVAL` into `9(16)`, read CCXREF, account filled. Neither: | `Card Number must be Numeric...` / `Account or Card Number must be entered...` | L210-231 |
| VALIDATE-INPUT-DATA-FIELDS | If a key error occurred all data fields are cleared. Required in order: type, category, source, description, amount, orig date, proc date, merchant id, name, city, zip. | `Type CD can NOT be empty...` / `Category CD can NOT be empty...` / `Source can NOT be empty...` / `Description can NOT be empty...` / `Amount can NOT be empty...` / `Orig Date can NOT be empty...` / `Proc Date can NOT be empty...` / `Merchant ID can NOT be empty...` / `Merchant Name can NOT be empty...` / `Merchant City can NOT be empty...` / `Merchant Zip can NOT be empty...` | L237-317 |
| VALIDATE-INPUT-DATA-FIELDS | Type and category must be NUMERIC. | `Type CD must be Numeric...` / `Category CD must be Numeric...` | L322-334 |
| VALIDATE-INPUT-DATA-FIELDS | Amount must be exactly sign (`-`/`+`) + 8 digits + `.` + 2 digits. | `Amount should be in format -99999999.99` | L339-348 |
| VALIDATE-INPUT-DATA-FIELDS | Orig and proc date must be `9999-99-99`. | `Orig Date should be in format YYYY-MM-DD` / `Proc Date should be in format YYYY-MM-DD` | L353-378 |
| VALIDATE-INPUT-DATA-FIELDS | Amount re-displayed via `NUMVAL-C` into `S9(9)V99` (L58) and `+99999999.99` (L59). Both dates validated with `CALL 'CSUTLDTC'` (`YYYY-MM-DD`; severity `0000` or message `2513` accepted). | `Orig Date - Not a valid date...` / `Proc Date - Not a valid date...` | L383-427 |
| VALIDATE-INPUT-DATA-FIELDS | Merchant id must be NUMERIC. | `Merchant ID must be Numeric...` | L430-436 |
| ADD-TRANSACTION | STARTBR at HIGH-VALUES, READPREV, ENDBR: last id + 1 in `9(16)` (L57). Record from the screen fields; amount `NUMVAL-C`; card from the screen/xref; timestamps = the 10-character dates (rest of the `X(26)` field spaces). WRITE. | - | L442-466 |
| COPY-LAST-TRAN-DATA | PF5: validate keys, read the last TRANSACT record (any card), copy its type, category, source, amount, description, dates and merchant fields onto the screen, then run PROCESS-ENTER-KEY. | - | L471-495 |
| READ-CXACAIX-FILE | `READ DATASET('CXACAIX') RIDFLD(XREF-ACCT-ID)`. NOTFND / other: | `Account ID NOT found...` / `Unable to lookup Acct in XREF AIX file...` | L576-607 |
| READ-CCXREF-FILE | `READ DATASET('CCXREF') RIDFLD(XREF-CARD-NUM)`. NOTFND / other: | `Card Number NOT found...` / `Unable to lookup Card # in XREF file...` | L609-640 |
| STARTBR-TRANSACT-FILE | NOTFND / other: | `Transaction ID NOT found...` / `Unable to lookup Transaction...` | L642-671 |
| READPREV-TRANSACT-FILE | ENDFILE accepted silently; other: | `Unable to lookup Transaction...` | L673-700 |
| ENDBR-TRANSACT-FILE | ENDBR. | - | L702-709 |
| WRITE-TRANSACT-FILE | `WRITE DATASET('TRANSACT') RIDFLD(TRAN-ID)`. NORMAL: fields cleared, green `Transaction added successfully. ` + ` Your Tran ID is ` + id + `.`. | ` Your Tran ID is ` | L711-734 |
| WRITE-TRANSACT-FILE | DUPKEY/DUPREC / other: | `Tran ID already exist...` / `Unable to Add Transaction...` | L735-748 |
| RETURN-TO-PREV-SCREEN | XCTL to CDEMO-TO-PROGRAM (default `COSGN00C`). | - | L500-514 |
| SEND-TRNADD-SCREEN | SEND MAP ERASE CURSOR then `RETURN TRANSID('CT02')`. | - | L516-537 |
| RECEIVE-TRNADD-SCREEN | RECEIVE MAP. | - | L539-550 |
| POPULATE-HEADER-INFO | Titles, tran/program, date, time. | - | L552-574 |
| CLEAR-CURRENT-SCREEN | Clear and resend. | - | L754-757 |
| INITIALIZE-ALL-FIELDS | All fields and message to spaces. | - | L762-780 |

- Type/category are not checked against TRANTYPE/TRANCATG here; CBTRN03C abends later on an unknown type or category (`app/cbl/CBTRN03C.cbl:494-512`).
- READPREV ENDFILE moves ZEROS to TRAN-ID (L688-689), which gives id 1. STARTBR NOTFND sends `Transaction ID NOT found...` and SEND-TRNADD-SCREEN ends the task with EXEC CICS RETURN (L655-660, L530-534).
- **Assumption:** on an empty cluster, STARTBR at HIGH-VALUES may return NOTFND, so no transaction can be added until TRANSACT has a record. Confirm on CICS.

<!-- BEGIN GENERATED SOURCE FACTS: do not edit below this line -->

## Source facts

Generated by `scripts/business_rules/source_facts.py` from `app/cbl/COTRN02C.cbl` (783 lines, online (CICS)). `Lnnn` is a line of `app/cbl/COTRN02C.cbl`; other citations name their file. Do not edit by hand.

Copybooks: COCOM01Y (L71), COTRN02 (L82), COTTL01Y (L84), CSDAT01Y (L85), CSMSG01Y (L86), CVTRA05Y (L88), CVACT01Y (L89), CVACT03Y (L90), DFHAID (L92), DFHBMSCA (L93)

#### Paragraphs

| Paragraph | Lines | Performs / GO TO | Performed by |
|---|---|---|---|
| MAIN-PARA | L107-159 | RETURN-TO-PREV-SCREEN, PROCESS-ENTER-KEY, SEND-TRNADD-SCREEN, RECEIVE-TRNADD-SCREEN, CLEAR-CURRENT-SCREEN, COPY-LAST-TRAN-DATA | - |
| PROCESS-ENTER-KEY | L164-188 | VALIDATE-INPUT-KEY-FIELDS, VALIDATE-INPUT-DATA-FIELDS, ADD-TRANSACTION, SEND-TRNADD-SCREEN | MAIN-PARA, COPY-LAST-TRAN-DATA |
| VALIDATE-INPUT-KEY-FIELDS | L193-230 | SEND-TRNADD-SCREEN, READ-CXACAIX-FILE, READ-CCXREF-FILE | PROCESS-ENTER-KEY, COPY-LAST-TRAN-DATA |
| VALIDATE-INPUT-DATA-FIELDS | L235-437 | SEND-TRNADD-SCREEN | PROCESS-ENTER-KEY |
| ADD-TRANSACTION | L442-466 | STARTBR-TRANSACT-FILE, READPREV-TRANSACT-FILE, ENDBR-TRANSACT-FILE, WRITE-TRANSACT-FILE | PROCESS-ENTER-KEY |
| COPY-LAST-TRAN-DATA | L471-495 | VALIDATE-INPUT-KEY-FIELDS, STARTBR-TRANSACT-FILE, READPREV-TRANSACT-FILE, ENDBR-TRANSACT-FILE, PROCESS-ENTER-KEY | MAIN-PARA |
| RETURN-TO-PREV-SCREEN | L500-511 | - | MAIN-PARA |
| SEND-TRNADD-SCREEN | L516-534 | POPULATE-HEADER-INFO | MAIN-PARA, PROCESS-ENTER-KEY, VALIDATE-INPUT-KEY-FIELDS, VALIDATE-INPUT-DATA-FIELDS, READ-CXACAIX-FILE, READ-CCXREF-FILE, STARTBR-TRANSACT-FILE, READPREV-TRANSACT-FILE, WRITE-TRANSACT-FILE, CLEAR-CURRENT-SCREEN |
| RECEIVE-TRNADD-SCREEN | L539-547 | - | MAIN-PARA |
| POPULATE-HEADER-INFO | L552-571 | - | SEND-TRNADD-SCREEN |
| READ-CXACAIX-FILE | L576-604 | SEND-TRNADD-SCREEN | VALIDATE-INPUT-KEY-FIELDS |
| READ-CCXREF-FILE | L609-637 | SEND-TRNADD-SCREEN | VALIDATE-INPUT-KEY-FIELDS |
| STARTBR-TRANSACT-FILE | L642-668 | SEND-TRNADD-SCREEN | ADD-TRANSACTION, COPY-LAST-TRAN-DATA |
| READPREV-TRANSACT-FILE | L673-697 | SEND-TRNADD-SCREEN | ADD-TRANSACTION, COPY-LAST-TRAN-DATA |
| ENDBR-TRANSACT-FILE | L702-706 | - | ADD-TRANSACTION, COPY-LAST-TRAN-DATA |
| WRITE-TRANSACT-FILE | L711-749 | INITIALIZE-ALL-FIELDS, SEND-TRNADD-SCREEN | ADD-TRANSACTION |
| CLEAR-CURRENT-SCREEN | L754-757 | INITIALIZE-ALL-FIELDS, SEND-TRNADD-SCREEN | MAIN-PARA |
| INITIALIZE-ALL-FIELDS | L762-779 | - | WRITE-TRANSACT-FILE, CLEAR-CURRENT-SCREEN |

#### Messages

| Condition (SET ... TO TRUE) | Field | Text | Defined | Set in |
|---|---|---|---|---|
| ERR-FLG-ON | WS-ERR-FLG | `Y` | app/cbl/COTRN02C.cbl:45 | not set |
| ERR-FLG-OFF | WS-ERR-FLG | `N` | app/cbl/COTRN02C.cbl:46 | MAIN-PARA L109 |

Literals moved or strung into message/error fields:

| Line | Paragraph | Verb | Target | Text |
|---|---|---|---|---|
| L178 | PROCESS-ENTER-KEY | MOVE | WS-MESSAGE | `Confirm to add this transaction...` |
| L184 | PROCESS-ENTER-KEY | MOVE | WS-MESSAGE | `Invalid value. Valid values are (Y/N)...` |
| L199 | VALIDATE-INPUT-KEY-FIELDS | MOVE | WS-MESSAGE | `Account ID must be Numeric...` |
| L213 | VALIDATE-INPUT-KEY-FIELDS | MOVE | WS-MESSAGE | `Card Number must be Numeric...` |
| L226 | VALIDATE-INPUT-KEY-FIELDS | MOVE | WS-MESSAGE | `Account or Card Number must be entered...` |
| L254 | VALIDATE-INPUT-DATA-FIELDS | MOVE | WS-MESSAGE | `Type CD can NOT be empty...` |
| L260 | VALIDATE-INPUT-DATA-FIELDS | MOVE | WS-MESSAGE | `Category CD can NOT be empty...` |
| L266 | VALIDATE-INPUT-DATA-FIELDS | MOVE | WS-MESSAGE | `Source can NOT be empty...` |
| L272 | VALIDATE-INPUT-DATA-FIELDS | MOVE | WS-MESSAGE | `Description can NOT be empty...` |
| L278 | VALIDATE-INPUT-DATA-FIELDS | MOVE | WS-MESSAGE | `Amount can NOT be empty...` |
| L284 | VALIDATE-INPUT-DATA-FIELDS | MOVE | WS-MESSAGE | `Orig Date can NOT be empty...` |
| L290 | VALIDATE-INPUT-DATA-FIELDS | MOVE | WS-MESSAGE | `Proc Date can NOT be empty...` |
| L296 | VALIDATE-INPUT-DATA-FIELDS | MOVE | WS-MESSAGE | `Merchant ID can NOT be empty...` |
| L302 | VALIDATE-INPUT-DATA-FIELDS | MOVE | WS-MESSAGE | `Merchant Name can NOT be empty...` |
| L308 | VALIDATE-INPUT-DATA-FIELDS | MOVE | WS-MESSAGE | `Merchant City can NOT be empty...` |
| L314 | VALIDATE-INPUT-DATA-FIELDS | MOVE | WS-MESSAGE | `Merchant Zip can NOT be empty...` |
| L325 | VALIDATE-INPUT-DATA-FIELDS | MOVE | WS-MESSAGE | `Type CD must be Numeric...` |
| L331 | VALIDATE-INPUT-DATA-FIELDS | MOVE | WS-MESSAGE | `Category CD must be Numeric...` |
| L345 | VALIDATE-INPUT-DATA-FIELDS | MOVE | WS-MESSAGE | `Amount should be in format -99999999.99` |
| L360 | VALIDATE-INPUT-DATA-FIELDS | MOVE | WS-MESSAGE | `Orig Date should be in format YYYY-MM-DD` |
| L375 | VALIDATE-INPUT-DATA-FIELDS | MOVE | WS-MESSAGE | `Proc Date should be in format YYYY-MM-DD` |
| L401 | VALIDATE-INPUT-DATA-FIELDS | MOVE | WS-MESSAGE | `Orig Date - Not a valid date...` |
| L421 | VALIDATE-INPUT-DATA-FIELDS | MOVE | WS-MESSAGE | `Proc Date - Not a valid date...` |
| L432 | VALIDATE-INPUT-DATA-FIELDS | MOVE | WS-MESSAGE | `Merchant ID must be Numeric...` |
| L593 | READ-CXACAIX-FILE | MOVE | WS-MESSAGE | `Account ID NOT found...` |
| L600 | READ-CXACAIX-FILE | MOVE | WS-MESSAGE | `Unable to lookup Acct in XREF AIX file...` |
| L626 | READ-CCXREF-FILE | MOVE | WS-MESSAGE | `Card Number NOT found...` |
| L633 | READ-CCXREF-FILE | MOVE | WS-MESSAGE | `Unable to lookup Card # in XREF file...` |
| L657 | STARTBR-TRANSACT-FILE | MOVE | WS-MESSAGE | `Transaction ID NOT found...` |
| L664 | STARTBR-TRANSACT-FILE | MOVE | WS-MESSAGE | `Unable to lookup Transaction...` |
| L693 | READPREV-TRANSACT-FILE | MOVE | WS-MESSAGE | `Unable to lookup Transaction...` |
| L728 | WRITE-TRANSACT-FILE | STRING | WS-MESSAGE | `Transaction added successfully.` |
| L730 | WRITE-TRANSACT-FILE | STRING | WS-MESSAGE | ` Your Tran ID is` |
| L738 | WRITE-TRANSACT-FILE | MOVE | WS-MESSAGE | `Tran ID already exist...` |
| L745 | WRITE-TRANSACT-FILE | MOVE | WS-MESSAGE | `Unable to Add Transaction...` |

#### DISPLAY statements

| Line | Paragraph | Operands |
|---|---|---|
| L598 | READ-CXACAIX-FILE | `'RESP:' WS-RESP-CD 'REAS:' WS-REAS-CD` |
| L631 | READ-CCXREF-FILE | `'RESP:' WS-RESP-CD 'REAS:' WS-REAS-CD` |
| L662 | STARTBR-TRANSACT-FILE | `'RESP:' WS-RESP-CD 'REAS:' WS-REAS-CD` |
| L691 | READPREV-TRANSACT-FILE | `'RESP:' WS-RESP-CD 'REAS:' WS-REAS-CD` |
| L743 | WRITE-TRANSACT-FILE | `'RESP:' WS-RESP-CD 'REAS:' WS-REAS-CD` |

#### File I/O

| Line | Paragraph | Operation | File / dataset | Key (RIDFLD) | Record | Options | RESP |
|---|---|---|---|---|---|---|---|
| L578 | READ-CXACAIX-FILE | CICS READ | WS-CXACAIX-FILE = 'CXACAIX' | XREF-ACCT-ID len LENGTH OF XREF-ACCT-ID | CARD-XREF-RECORD | - | WS-RESP-CD |
| L611 | READ-CCXREF-FILE | CICS READ | WS-CCXREF-FILE = 'CCXREF' | XREF-CARD-NUM len LENGTH OF XREF-CARD-NUM | CARD-XREF-RECORD | - | WS-RESP-CD |
| L644 | STARTBR-TRANSACT-FILE | CICS STARTBR | WS-TRANSACT-FILE = 'TRANSACT' | TRAN-ID len LENGTH OF TRAN-ID | - | - | WS-RESP-CD |
| L675 | READPREV-TRANSACT-FILE | CICS READPREV | WS-TRANSACT-FILE = 'TRANSACT' | TRAN-ID len LENGTH OF TRAN-ID | TRAN-RECORD | - | WS-RESP-CD |
| L704 | ENDBR-TRANSACT-FILE | CICS ENDBR | WS-TRANSACT-FILE = 'TRANSACT' | - | - | - | - |
| L713 | WRITE-TRANSACT-FILE | CICS WRITE | WS-TRANSACT-FILE = 'TRANSACT' | TRAN-ID len LENGTH OF TRAN-ID | TRAN-RECORD | - | WS-RESP-CD |

#### CICS program control and terminal I/O

| Line | Paragraph | Command | Options |
|---|---|---|---|
| L156 | MAIN-PARA | RETURN | TRANSID(WS-TRANID) COMMAREA(CARDDEMO-COMMAREA) |
| L508 | RETURN-TO-PREV-SCREEN | XCTL | PROGRAM(CDEMO-TO-PROGRAM) COMMAREA(CARDDEMO-COMMAREA) |
| L522 | SEND-TRNADD-SCREEN | SEND | MAP('COTRN2A') MAPSET('COTRN02') FROM(COTRN2AO) ERASE CURSOR |
| L530 | SEND-TRNADD-SCREEN | RETURN | TRANSID(WS-TRANID) COMMAREA(CARDDEMO-COMMAREA) |
| L541 | RECEIVE-TRNADD-SCREEN | RECEIVE | MAP('COTRN2A') MAPSET('COTRN02') INTO(COTRN2AI) |

#### Arithmetic

| Line | Paragraph | Statement | Receiving field: PIC | ROUNDED | ON SIZE ERROR |
|---|---|---|---|---|---|
| L204 | VALIDATE-INPUT-KEY-FIELDS | `COMPUTE WS-ACCT-ID-N = FUNCTION NUMVAL ( ACTIDINI OF COTRN2AI )` | WS-ACCT-ID-N: 9(11) | no | no |
| L218 | VALIDATE-INPUT-KEY-FIELDS | `COMPUTE WS-CARD-NUM-N = FUNCTION NUMVAL ( CARDNINI OF COTRN2AI )` | WS-CARD-NUM-N: 9(16) | no | no |
| L383 | VALIDATE-INPUT-DATA-FIELDS | `COMPUTE WS-TRAN-AMT-N = FUNCTION NUMVAL-C ( TRNAMTI OF COTRN2AI )` | WS-TRAN-AMT-N: S9(9)V99 | no | no |
| L449 | ADD-TRANSACTION | `ADD 1 TO WS-TRAN-ID-N` | WS-TRAN-ID-N: 9(16) | no | no |
| L456 | ADD-TRANSACTION | `COMPUTE WS-TRAN-AMT-N = FUNCTION NUMVAL-C ( TRNAMTI OF COTRN2AI )` | WS-TRAN-AMT-N: S9(9)V99 | no | no |

#### Calls, abend and return-code handling

| Line | Paragraph | Statement |
|---|---|---|
| L393 | VALIDATE-INPUT-DATA-FIELDS | `CALL 'CSUTLDTC' USING CSUTLDTC-DATE CSUTLDTC-DATE-FORMAT CSUTLDTC-RESULT` |
| L413 | VALIDATE-INPUT-DATA-FIELDS | `CALL 'CSUTLDTC' USING CSUTLDTC-DATE CSUTLDTC-DATE-FORMAT CSUTLDTC-RESULT` |

#### Screen `COTRN02` (`app/bms/COTRN02.bms`)

Maps: COTRN2A (line 26, SIZE=(24,80))

Named fields (unnamed DFHMDF literals are labels):

| Field | BMS line | POS | LEN | ATTRB | Colour / HILIGHT | Initial / PICIN / PICOUT |
|---|---|---|---|---|---|---|
| TRNNAME | 34 | (1,7) | 4 | ASKIP,FSET,NORM | BLUE | - |
| TITLE01 | 38 | (1,21) | 40 | ASKIP,FSET,NORM | YELLOW | - |
| CURDATE | 47 | (1,71) | 8 | ASKIP,FSET,NORM | BLUE | 'mm/dd/yy' |
| PGMNAME | 57 | (2,7) | 8 | ASKIP,FSET,NORM | BLUE | - |
| TITLE02 | 61 | (2,21) | 40 | ASKIP,FSET,NORM | YELLOW | - |
| CURTIME | 70 | (2,71) | 8 | ASKIP,FSET,NORM | BLUE | 'hh:mm:ss' |
| ACTIDIN | 85 | (6,21) | 11 | FSET,IC,NORM,UNPROT | GREEN UNDERLINE | ' ' |
| CARDNIN | 104 | (6,55) | 16 | FSET,NORM,UNPROT | GREEN UNDERLINE | - |
| TTYPCD | 122 | (10,15) | 2 | FSET,NORM,UNPROT | GREEN UNDERLINE | ' ' |
| TCATCD | 135 | (10,36) | 4 | FSET,NORM,UNPROT | GREEN UNDERLINE | ' ' |
| TRNSRC | 148 | (10,54) | 10 | FSET,NORM,UNPROT | GREEN UNDERLINE | ' ' |
| TDESC | 161 | (12,19) | 60 | FSET,NORM,UNPROT | GREEN UNDERLINE | ' ' |
| TRNAMT | 174 | (14,14) | 12 | FSET,NORM,UNPROT | GREEN UNDERLINE | ' ' |
| TORIGDT | 187 | (14,42) | 10 | FSET,NORM,UNPROT | GREEN UNDERLINE | ' ' |
| TPROCDT | 200 | (14,68) | 10 | FSET,NORM,UNPROT | GREEN UNDERLINE | ' ' |
| MID | 228 | (16,19) | 9 | FSET,NORM,UNPROT | GREEN UNDERLINE | ' ' |
| MNAME | 241 | (16,48) | 30 | FSET,NORM,UNPROT | GREEN UNDERLINE | ' ' |
| MCITY | 254 | (18,21) | 25 | FSET,NORM,UNPROT | GREEN UNDERLINE | ' ' |
| MZIP | 267 | (18,67) | 10 | FSET,NORM,UNPROT | GREEN UNDERLINE | ' ' |
| CONFIRM | 281 | (21,63) | 1 | FSET,NORM,UNPROT | GREEN UNDERLINE | - |
| ERRMSG | 293 | (23,1) | 78 | ASKIP,BRT,FSET | RED | - |

Screen labels: `Tran:` ((1,1), line 29); `Date:` ((1,65), line 42); `Prog:` ((2,1), line 52); `Time:` ((2,65), line 65); `Add Transaction` ((4,30), line 75); `Enter Acct #:` ((6,6), line 80); `(or)` ((6,37), line 94); `Card #:` ((6,46), line 99); `----------------------------------------------------------------------` ((8,6), line 111); `Type CD:` ((10,6), line 117); `Category CD:` ((10,23), line 130); `Source:` ((10,46), line 143); `Description:` ((12,6), line 156); `Amount:` ((14,6), line 169); `Orig Date:` ((14,31), line 182); `Proc Date:` ((14,57), line 195); `(-99999999.99)` ((15,13), line 208); `(YYYY-MM-DD)` ((15,41), line 213); `(YYYY-MM-DD)` ((15,67), line 218); `Merchant ID:` ((16,6), line 223); `Merchant Name:` ((16,33), line 236); `Merchant City:` ((18,6), line 249); `Merchant Zip:` ((18,53), line 262); `You are about to add this transaction. Please confirm :` ((21,6), line 275); `(Y/N)` ((21,66), line 288); `ENTER=Continue  F3=Back  F4=Clear  F5=Copy LastTran.` ((24,1), line 297)

Program-side attribute, colour and cursor settings on map fields:

| Line | Paragraph | Field | Setting | Value |
|---|---|---|---|---|
| L123 | MAIN-PARA | ACTIDIN | cursor (length -1) | -1 |
| L180 | PROCESS-ENTER-KEY | CONFIRM | cursor (length -1) | -1 |
| L186 | PROCESS-ENTER-KEY | CONFIRM | cursor (length -1) | -1 |
| L201 | VALIDATE-INPUT-KEY-FIELDS | ACTIDIN | cursor (length -1) | -1 |
| L215 | VALIDATE-INPUT-KEY-FIELDS | CARDNIN | cursor (length -1) | -1 |
| L228 | VALIDATE-INPUT-KEY-FIELDS | ACTIDIN | cursor (length -1) | -1 |
| L256 | VALIDATE-INPUT-DATA-FIELDS | TTYPCD | cursor (length -1) | -1 |
| L262 | VALIDATE-INPUT-DATA-FIELDS | TCATCD | cursor (length -1) | -1 |
| L268 | VALIDATE-INPUT-DATA-FIELDS | TRNSRC | cursor (length -1) | -1 |
| L274 | VALIDATE-INPUT-DATA-FIELDS | TDESC | cursor (length -1) | -1 |
| L280 | VALIDATE-INPUT-DATA-FIELDS | TRNAMT | cursor (length -1) | -1 |
| L286 | VALIDATE-INPUT-DATA-FIELDS | TORIGDT | cursor (length -1) | -1 |
| L292 | VALIDATE-INPUT-DATA-FIELDS | TPROCDT | cursor (length -1) | -1 |
| L298 | VALIDATE-INPUT-DATA-FIELDS | MID | cursor (length -1) | -1 |
| L304 | VALIDATE-INPUT-DATA-FIELDS | MNAME | cursor (length -1) | -1 |
| L310 | VALIDATE-INPUT-DATA-FIELDS | MCITY | cursor (length -1) | -1 |
| L316 | VALIDATE-INPUT-DATA-FIELDS | MZIP | cursor (length -1) | -1 |
| L327 | VALIDATE-INPUT-DATA-FIELDS | TTYPCD | cursor (length -1) | -1 |
| L333 | VALIDATE-INPUT-DATA-FIELDS | TCATCD | cursor (length -1) | -1 |
| L347 | VALIDATE-INPUT-DATA-FIELDS | TRNAMT | cursor (length -1) | -1 |
| L362 | VALIDATE-INPUT-DATA-FIELDS | TORIGDT | cursor (length -1) | -1 |
| L377 | VALIDATE-INPUT-DATA-FIELDS | TPROCDT | cursor (length -1) | -1 |
| L404 | VALIDATE-INPUT-DATA-FIELDS | TORIGDT | cursor (length -1) | -1 |
| L424 | VALIDATE-INPUT-DATA-FIELDS | TPROCDT | cursor (length -1) | -1 |
| L434 | VALIDATE-INPUT-DATA-FIELDS | MID | cursor (length -1) | -1 |
| L595 | READ-CXACAIX-FILE | ACTIDIN | cursor (length -1) | -1 |
| L602 | READ-CXACAIX-FILE | ACTIDIN | cursor (length -1) | -1 |
| L628 | READ-CCXREF-FILE | CARDNIN | cursor (length -1) | -1 |
| L635 | READ-CCXREF-FILE | CARDNIN | cursor (length -1) | -1 |
| L659 | STARTBR-TRANSACT-FILE | ACTIDIN | cursor (length -1) | -1 |
| L666 | STARTBR-TRANSACT-FILE | ACTIDIN | cursor (length -1) | -1 |
| L695 | READPREV-TRANSACT-FILE | ACTIDIN | cursor (length -1) | -1 |
| L727 | WRITE-TRANSACT-FILE | ERRMSG | colour | DFHGREEN |
| L740 | WRITE-TRANSACT-FILE | ACTIDIN | cursor (length -1) | -1 |
| L747 | WRITE-TRANSACT-FILE | ACTIDIN | cursor (length -1) | -1 |
| L764 | INITIALIZE-ALL-FIELDS | ACTIDIN | cursor (length -1) | -1 |
