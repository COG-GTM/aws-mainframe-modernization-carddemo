# COBIL00C business rules

Online bill payment (transaction `CB00`, program `COBIL00C`, L37-38; mapset `COBIL00` map `COBIL0A`). Pays the **full current
balance** of an account: writes a payment transaction to TRANSACT (`TRANSACT`, L40) and REWRITEs ACCTDAT (`ACCTDAT `, L41).
Card number comes from the account-id alternate index CXACAIX (`CXACAIX `, L42).

## Business rules

| Paragraph | Rule | Message | Source |
|---|---|---|---|
| MAIN-PARA | No commarea: XCTL to `COSGN00C`. First entry: if an account was passed in CDEMO-CB00-TRN-SELECTED it is looked up at once. | - | L107-122 |
| MAIN-PARA | ENTER processes; PF3 returns to CDEMO-FROM-PROGRAM (default `COMEN01C`); PF4 clears; other keys: | `Invalid key pressed. Please see below...` (app/cpy/CSMSG01Y.cpy:20-21) | L124-142 |
| MAIN-PARA | `RETURN TRANSID('CB00')` with the commarea. | - | L146-150 |
| PROCESS-ENTER-KEY | Account id blank: | `Acct ID can NOT be empty...` | L158-164 |
| PROCESS-ENTER-KEY | Entered id is used as ACCT-ID and XREF-ACCT-ID (no numeric check). Confirm `Y`/`y`: pay; `N`/`n`: clear screen; blank: look up and show balance only; anything else: | `Invalid value. Valid values are (Y/N)...` | L169-191 |
| PROCESS-ENTER-KEY | Shows the current balance (via WS-CURR-BAL). Balance <= 0: | `You have nothing to pay...` | L192-206 |
| PROCESS-ENTER-KEY | Pay (confirm Y): read CXACAIX for the card; browse TRANSACT from HIGH-VALUES backwards to the last id; new id = last id + 1 in `9(16)` WS-TRAN-ID-NUM. | - | L210-219 |
| PROCESS-ENTER-KEY | New TRAN-RECORD: type `02`, category 2, source `POS TERM`, description `BILL PAYMENT - ONLINE`, amount = ACCT-CURR-BAL, card = XREF card, merchant id 999999999, name `BILL PAYMENT`, city and zip `N/A`, original and processed timestamp = now. WRITE. | - | L218-233 |
| PROCESS-ENTER-KEY | `COMPUTE ACCT-CURR-BAL = ACCT-CURR-BAL - TRAN-AMT` (`S9(10)V99` minus `S9(09)V99`, `app/cpy/CVACT01Y.cpy:7`, `app/cpy/CVTRA05Y.cpy:10`), then REWRITE. Balance becomes 0.00. | - | L234-235 |
| PROCESS-ENTER-KEY | Not confirmed (blank): | `Confirm to make a bill payment...` | L236-242 |
| GET-CURRENT-TIMESTAMP | ASKTIME / FORMATTIME into WS-TIMESTAMP `YYYY-MM-DD HH:MM:SS.000000`. | - | L249-271 |
| RETURN-TO-PREV-SCREEN | XCTL to CDEMO-TO-PROGRAM (default `COSGN00C`), from-tranid/program set, context 0. | - | L273-287 |
| SEND-BILLPAY-SCREEN | Header, message, SEND MAP ERASE CURSOR. | - | L289-304 |
| RECEIVE-BILLPAY-SCREEN | RECEIVE MAP. | - | L306-317 |
| POPULATE-HEADER-INFO | Titles, tran/program, date, time. | - | L319-341 |
| READ-ACCTDAT-FILE | `EXEC CICS READ DATASET('ACCTDAT') RIDFLD(ACCT-ID) UPDATE` (key `9(11)`), even on the look-up-only path. NOTFND / other: | `Account ID NOT found...` / `Unable to lookup Account...` | L343-375 |
| UPDATE-ACCTDAT-FILE | `EXEC CICS REWRITE DATASET('ACCTDAT')`. NOTFND / other: | `Account ID NOT found...` / `Unable to Update Account...` | L377-406 |
| READ-CXACAIX-FILE | `EXEC CICS READ DATASET('CXACAIX') RIDFLD(XREF-ACCT-ID)` (no UPDATE). NOTFND / other: | `Account ID NOT found...` / `Unable to lookup XREF AIX file...` | L408-439 |
| STARTBR-TRANSACT-FILE | STARTBR at TRAN-ID. NOTFND / other: | `Transaction ID NOT found...` / `Unable to lookup Transaction...` | L441-470 |
| READPREV-TRANSACT-FILE | READPREV; ENDFILE (empty file) is accepted silently. Other: | `Unable to lookup Transaction...` | L472-499 |
| ENDBR-TRANSACT-FILE | ENDBR. | - | L501-508 |
| WRITE-TRANSACT-FILE | `EXEC CICS WRITE DATASET('TRANSACT') RIDFLD(TRAN-ID)`. NORMAL: fields cleared, green `Payment successful. ` + ` Your Transaction ID is ` + id + `.`. | ` Your Transaction ID is ` | L510-532 |
| WRITE-TRANSACT-FILE | DUPKEY/DUPREC / other: | `Tran ID already exist...` / `Unable to Add Bill pay Transaction...` | L533-547 |
| WRITE-TRANSACT-FILE | **Source defect:** after a failed WRITE the paragraph only sends the error screen (SEND-BILLPAY-SCREEN has no RETURN, L289-301) and returns. PROCESS-ENTER-KEY then still computes ACCT-CURR-BAL = 0.00 and runs UPDATE-ACCTDAT-FILE (L234-235). If that REWRITE succeeds, the stored balance is 0.00 with no transaction written; if it fails, the REWRITE error is sent as well. This is the source behaviour; the port departs from it (see the s5.4 port decision below). | - | L533-547 |
| CLEAR-CURRENT-SCREEN | Clear and resend. | - | L552-555 |
| INITIALIZE-ALL-FIELDS | Account id, balance, confirm and message to spaces. | - | L560-566 |

- **Port decision (plan step s5.4):** the port deliberately does not reproduce the zero-balance-on-failed-write defect above. The payment WRITE and the account balance update run in one DB transaction, so a failed WRITE leaves the balance unchanged. Parity tests must expect this difference.

## Residual risks (keep for parity)

- **Truncation:** TRAN-AMT is `S9(09)V99`; a balance of 1,000,000,000.00 or more loses its high-order digit in the MOVE (L224), and the COMPUTE (L234) then leaves that amount on the account. No ON SIZE ERROR.
- TRANSACT WRITE happens before the account REWRITE (L233-235); if the REWRITE fails, the payment transaction stays written (no SYNCPOINT ROLLBACK). Source behaviour only: under the s5.4 single DB transaction the port rolls the payment back too.
- READPREV ENDFILE moves ZEROS to TRAN-ID (L487-488), which gives id 1 (L216-217). STARTBR NOTFND sends `Transaction ID NOT found...`, but SEND-BILLPAY-SCREEN has no RETURN, so processing continues (L441-467).
- **Assumption:** on an empty cluster, STARTBR at HIGH-VALUES may return NOTFND. READPREV and ENDBR still run after that (L214-215), and ENDBR has no RESP (L501-508), so the failed browse may abend the task before an id is allocated. Confirm on CICS, or seed TRANSACT, before relying on id 1.

<!-- BEGIN GENERATED SOURCE FACTS: do not edit below this line -->

## Source facts

Generated by `scripts/business_rules/source_facts.py` from `app/cbl/COBIL00C.cbl` (572 lines, online (CICS)). `Lnnn` is a line of `app/cbl/COBIL00C.cbl`; other citations name their file. Do not edit by hand.

Copybooks: COCOM01Y (L63), COBIL00 (L74), COTTL01Y (L76), CSDAT01Y (L77), CSMSG01Y (L78), CVACT01Y (L80), CVACT03Y (L81), CVTRA05Y (L82), DFHAID (L84), DFHBMSCA (L85)

#### Paragraphs

| Paragraph | Lines | Performs / GO TO | Performed by |
|---|---|---|---|
| MAIN-PARA | L99-149 | RETURN-TO-PREV-SCREEN, PROCESS-ENTER-KEY, SEND-BILLPAY-SCREEN, RECEIVE-BILLPAY-SCREEN, CLEAR-CURRENT-SCREEN | - |
| PROCESS-ENTER-KEY | L154-244 | SEND-BILLPAY-SCREEN, READ-ACCTDAT-FILE, CLEAR-CURRENT-SCREEN, READ-CXACAIX-FILE, STARTBR-TRANSACT-FILE, READPREV-TRANSACT-FILE, ENDBR-TRANSACT-FILE, GET-CURRENT-TIMESTAMP, WRITE-TRANSACT-FILE, UPDATE-ACCTDAT-FILE | MAIN-PARA |
| GET-CURRENT-TIMESTAMP | L249-267 | - | PROCESS-ENTER-KEY |
| RETURN-TO-PREV-SCREEN | L273-284 | - | MAIN-PARA |
| SEND-BILLPAY-SCREEN | L289-301 | POPULATE-HEADER-INFO | MAIN-PARA, PROCESS-ENTER-KEY, READ-ACCTDAT-FILE, UPDATE-ACCTDAT-FILE, READ-CXACAIX-FILE, STARTBR-TRANSACT-FILE, READPREV-TRANSACT-FILE, WRITE-TRANSACT-FILE, CLEAR-CURRENT-SCREEN |
| RECEIVE-BILLPAY-SCREEN | L306-314 | - | MAIN-PARA |
| POPULATE-HEADER-INFO | L319-338 | - | SEND-BILLPAY-SCREEN |
| READ-ACCTDAT-FILE | L343-372 | SEND-BILLPAY-SCREEN | PROCESS-ENTER-KEY |
| UPDATE-ACCTDAT-FILE | L377-403 | SEND-BILLPAY-SCREEN | PROCESS-ENTER-KEY |
| READ-CXACAIX-FILE | L408-436 | SEND-BILLPAY-SCREEN | PROCESS-ENTER-KEY |
| STARTBR-TRANSACT-FILE | L441-467 | SEND-BILLPAY-SCREEN | PROCESS-ENTER-KEY |
| READPREV-TRANSACT-FILE | L472-496 | SEND-BILLPAY-SCREEN | PROCESS-ENTER-KEY |
| ENDBR-TRANSACT-FILE | L501-505 | - | PROCESS-ENTER-KEY |
| WRITE-TRANSACT-FILE | L510-547 | INITIALIZE-ALL-FIELDS, SEND-BILLPAY-SCREEN | PROCESS-ENTER-KEY |
| CLEAR-CURRENT-SCREEN | L552-555 | INITIALIZE-ALL-FIELDS, SEND-BILLPAY-SCREEN | MAIN-PARA, PROCESS-ENTER-KEY |
| INITIALIZE-ALL-FIELDS | L560-566 | - | WRITE-TRANSACT-FILE, CLEAR-CURRENT-SCREEN |

#### Messages

| Condition (SET ... TO TRUE) | Field | Text | Defined | Set in |
|---|---|---|---|---|
| ERR-FLG-ON | WS-ERR-FLG | `Y` | app/cbl/COBIL00C.cbl:44 | not set |
| ERR-FLG-OFF | WS-ERR-FLG | `N` | app/cbl/COBIL00C.cbl:45 | MAIN-PARA L101 |

Literals moved or strung into message/error fields:

| Line | Paragraph | Verb | Target | Text |
|---|---|---|---|---|
| L161 | PROCESS-ENTER-KEY | MOVE | WS-MESSAGE | `Acct ID can NOT be empty...` |
| L187 | PROCESS-ENTER-KEY | MOVE | WS-MESSAGE | `Invalid value. Valid values are (Y/N)...` |
| L201 | PROCESS-ENTER-KEY | MOVE | WS-MESSAGE | `You have nothing to pay...` |
| L237 | PROCESS-ENTER-KEY | MOVE | WS-MESSAGE | `Confirm to make a bill payment...` |
| L361 | READ-ACCTDAT-FILE | MOVE | WS-MESSAGE | `Account ID NOT found...` |
| L368 | READ-ACCTDAT-FILE | MOVE | WS-MESSAGE | `Unable to lookup Account...` |
| L392 | UPDATE-ACCTDAT-FILE | MOVE | WS-MESSAGE | `Account ID NOT found...` |
| L399 | UPDATE-ACCTDAT-FILE | MOVE | WS-MESSAGE | `Unable to Update Account...` |
| L425 | READ-CXACAIX-FILE | MOVE | WS-MESSAGE | `Account ID NOT found...` |
| L432 | READ-CXACAIX-FILE | MOVE | WS-MESSAGE | `Unable to lookup XREF AIX file...` |
| L456 | STARTBR-TRANSACT-FILE | MOVE | WS-MESSAGE | `Transaction ID NOT found...` |
| L463 | STARTBR-TRANSACT-FILE | MOVE | WS-MESSAGE | `Unable to lookup Transaction...` |
| L492 | READPREV-TRANSACT-FILE | MOVE | WS-MESSAGE | `Unable to lookup Transaction...` |
| L527 | WRITE-TRANSACT-FILE | STRING | WS-MESSAGE | `Payment successful.` |
| L528 | WRITE-TRANSACT-FILE | STRING | WS-MESSAGE | ` Your Transaction ID is` |
| L536 | WRITE-TRANSACT-FILE | MOVE | WS-MESSAGE | `Tran ID already exist...` |
| L543 | WRITE-TRANSACT-FILE | MOVE | WS-MESSAGE | `Unable to Add Bill pay Transaction...` |

#### DISPLAY statements

| Line | Paragraph | Operands |
|---|---|---|
| L366 | READ-ACCTDAT-FILE | `'RESP:' WS-RESP-CD 'REAS:' WS-REAS-CD` |
| L397 | UPDATE-ACCTDAT-FILE | `'RESP:' WS-RESP-CD 'REAS:' WS-REAS-CD` |
| L430 | READ-CXACAIX-FILE | `'RESP:' WS-RESP-CD 'REAS:' WS-REAS-CD` |
| L461 | STARTBR-TRANSACT-FILE | `'RESP:' WS-RESP-CD 'REAS:' WS-REAS-CD` |
| L490 | READPREV-TRANSACT-FILE | `'RESP:' WS-RESP-CD 'REAS:' WS-REAS-CD` |
| L541 | WRITE-TRANSACT-FILE | `'RESP:' WS-RESP-CD 'REAS:' WS-REAS-CD` |

#### File I/O

| Line | Paragraph | Operation | File / dataset | Key (RIDFLD) | Record | Options | RESP |
|---|---|---|---|---|---|---|---|
| L345 | READ-ACCTDAT-FILE | CICS READ | WS-ACCTDAT-FILE = 'ACCTDAT' | ACCT-ID len LENGTH OF ACCT-ID | ACCOUNT-RECORD | UPDATE | WS-RESP-CD |
| L379 | UPDATE-ACCTDAT-FILE | CICS REWRITE | WS-ACCTDAT-FILE = 'ACCTDAT' | - | ACCOUNT-RECORD | - | WS-RESP-CD |
| L410 | READ-CXACAIX-FILE | CICS READ | WS-CXACAIX-FILE = 'CXACAIX' | XREF-ACCT-ID len LENGTH OF XREF-ACCT-ID | CARD-XREF-RECORD | - | WS-RESP-CD |
| L443 | STARTBR-TRANSACT-FILE | CICS STARTBR | WS-TRANSACT-FILE = 'TRANSACT' | TRAN-ID len LENGTH OF TRAN-ID | - | - | WS-RESP-CD |
| L474 | READPREV-TRANSACT-FILE | CICS READPREV | WS-TRANSACT-FILE = 'TRANSACT' | TRAN-ID len LENGTH OF TRAN-ID | TRAN-RECORD | - | WS-RESP-CD |
| L503 | ENDBR-TRANSACT-FILE | CICS ENDBR | WS-TRANSACT-FILE = 'TRANSACT' | - | - | - | - |
| L512 | WRITE-TRANSACT-FILE | CICS WRITE | WS-TRANSACT-FILE = 'TRANSACT' | TRAN-ID len LENGTH OF TRAN-ID | TRAN-RECORD | - | WS-RESP-CD |

#### CICS program control and terminal I/O

| Line | Paragraph | Command | Options |
|---|---|---|---|
| L146 | MAIN-PARA | RETURN | TRANSID(WS-TRANID) COMMAREA(CARDDEMO-COMMAREA) |
| L251 | GET-CURRENT-TIMESTAMP | ASKTIME | ABSTIME(WS-ABS-TIME) |
| L255 | GET-CURRENT-TIMESTAMP | FORMATTIME | ABSTIME(WS-ABS-TIME) YYYYMMDD(WS-CUR-DATE-X10) DATESEP('-') TIME(WS-CUR-TIME-X08) TIMESEP(':') |
| L281 | RETURN-TO-PREV-SCREEN | XCTL | PROGRAM(CDEMO-TO-PROGRAM) COMMAREA(CARDDEMO-COMMAREA) |
| L295 | SEND-BILLPAY-SCREEN | SEND | MAP('COBIL0A') MAPSET('COBIL00') FROM(COBIL0AO) ERASE CURSOR |
| L308 | RECEIVE-BILLPAY-SCREEN | RECEIVE | MAP('COBIL0A') MAPSET('COBIL00') INTO(COBIL0AI) |

#### Arithmetic

| Line | Paragraph | Statement | Receiving field: PIC | ROUNDED | ON SIZE ERROR |
|---|---|---|---|---|---|
| L217 | PROCESS-ENTER-KEY | `ADD 1 TO WS-TRAN-ID-NUM` | WS-TRAN-ID-NUM: 9(16) | no | no |
| L234 | PROCESS-ENTER-KEY | `COMPUTE ACCT-CURR-BAL = ACCT-CURR-BAL - TRAN-AMT` | ACCT-CURR-BAL: S9(10)V99 | no | no |

#### Screen `COBIL00` (`app/bms/COBIL00.bms`)

Maps: COBIL0A (line 26, SIZE=(24,80))

Named fields (unnamed DFHMDF literals are labels):

| Field | BMS line | POS | LEN | ATTRB | Colour / HILIGHT | Initial / PICIN / PICOUT |
|---|---|---|---|---|---|---|
| TRNNAME | 34 | (1,7) | 4 | ASKIP,FSET,NORM | BLUE | - |
| TITLE01 | 38 | (1,21) | 40 | ASKIP,FSET,NORM | YELLOW | - |
| CURDATE | 47 | (1,71) | 8 | ASKIP,FSET,NORM | BLUE | 'mm/dd/yy' |
| PGMNAME | 57 | (2,7) | 8 | ASKIP,FSET,NORM | BLUE | - |
| TITLE02 | 61 | (2,21) | 40 | ASKIP,FSET,NORM | YELLOW | - |
| CURTIME | 70 | (2,71) | 8 | ASKIP,FSET,NORM | BLUE | 'hh:mm:ss' |
| ACTIDIN | 85 | (6,21) | 11 | FSET,IC,NORM,UNPROT | GREEN UNDERLINE | - |
| CURBAL | 103 | (11,32) | 14 | ASKIP,FSET,NORM | BLUE | - |
| CONFIRM | 115 | (15,60) | 1 | FSET,NORM,UNPROT | GREEN UNDERLINE | - |
| ERRMSG | 127 | (23,1) | 78 | ASKIP,BRT,FSET | RED | - |

Screen labels: `Tran:` ((1,1), line 29); `Date:` ((1,65), line 42); `Prog:` ((2,1), line 52); `Time:` ((2,65), line 65); `Bill Payment` ((4,35), line 75); `Enter Acct ID:` ((6,6), line 80); `----------------------------------------------------------------------` ((8,6), line 93); `Your current balance is:` ((11,6), line 98); `Do you want to pay your balance now. Please confirm:` ((15,6), line 109); `(Y/N)` ((15,63), line 122); `ENTER=Continue  F3=Back  F4=Clear` ((24,1), line 131)

Program-side attribute, colour and cursor settings on map fields:

| Line | Paragraph | Field | Setting | Value |
|---|---|---|---|---|
| L115 | MAIN-PARA | ACTIDIN | cursor (length -1) | -1 |
| L163 | PROCESS-ENTER-KEY | ACTIDIN | cursor (length -1) | -1 |
| L189 | PROCESS-ENTER-KEY | CONFIRM | cursor (length -1) | -1 |
| L203 | PROCESS-ENTER-KEY | ACTIDIN | cursor (length -1) | -1 |
| L239 | PROCESS-ENTER-KEY | CONFIRM | cursor (length -1) | -1 |
| L363 | READ-ACCTDAT-FILE | ACTIDIN | cursor (length -1) | -1 |
| L370 | READ-ACCTDAT-FILE | ACTIDIN | cursor (length -1) | -1 |
| L394 | UPDATE-ACCTDAT-FILE | ACTIDIN | cursor (length -1) | -1 |
| L401 | UPDATE-ACCTDAT-FILE | ACTIDIN | cursor (length -1) | -1 |
| L427 | READ-CXACAIX-FILE | ACTIDIN | cursor (length -1) | -1 |
| L434 | READ-CXACAIX-FILE | ACTIDIN | cursor (length -1) | -1 |
| L458 | STARTBR-TRANSACT-FILE | ACTIDIN | cursor (length -1) | -1 |
| L465 | STARTBR-TRANSACT-FILE | ACTIDIN | cursor (length -1) | -1 |
| L494 | READPREV-TRANSACT-FILE | ACTIDIN | cursor (length -1) | -1 |
| L526 | WRITE-TRANSACT-FILE | ERRMSG | colour | DFHGREEN |
| L538 | WRITE-TRANSACT-FILE | ACTIDIN | cursor (length -1) | -1 |
| L545 | WRITE-TRANSACT-FILE | ACTIDIN | cursor (length -1) | -1 |
| L562 | INITIALIZE-ALL-FIELDS | ACTIDIN | cursor (length -1) | -1 |
