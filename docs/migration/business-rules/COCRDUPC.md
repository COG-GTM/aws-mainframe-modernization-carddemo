# COCRDUPC business rules

Credit card update (transaction `CCUP`, mapset `COCRDUP` map `CCRDUPA`, L219-226). Fetches one card from
`CARDDAT` by card number, lets the user change embossed name, active status and expiry month/year, asks for
F5 confirmation, then locks the record (READ UPDATE), checks it was not changed by someone else, and REWRITEs it.

## Business rules

### State machine (CCUP-CHANGE-ACTION, L276-292)

| Value | Meaning |
|---|---|
| low-values / space | details not fetched: prompt for account + card |
| `S` | details shown |
| `E` | changes entered but invalid |
| `N` | changes valid, waiting for F5 |
| `C` | changes saved |
| `L` / `F` | save failed: lock error / rewrite error |

### Entry, keys and navigation

| Paragraph | Rule | Source |
|---|---|---|
| 0000-MAIN | `HANDLE ABEND LABEL(ABEND-ROUTINE)` for the whole task. | L370-372 |
| 0000-MAIN | No commarea, or arriving from the menu (`COMEN01C`) not re-entering: commarea reset, details not fetched. | L388-401 |
| 0000-MAIN | Valid keys: ENTER, PF3, PF5 only when state is `N`, PF12 only once details were fetched. Any other key is treated as ENTER. | L413-424 |
| 0000-MAIN | PF3, or state `C`/`L`/`F` when called from the card list: return to the caller (FROM-PROGRAM, default `COMEN01C`; FROM-TRANID default `CM00`). Coming from the list clears CDEMO-ACCT-ID / CDEMO-CARD-NUM. `EXEC CICS SYNCPOINT` then XCTL. | L435-481 |
| 0000-MAIN | Entry from `COCRDLIC` (or PF12 from it): account and card taken from the commarea as valid keys, record read, state `S`, screen sent. | L482-501 |
| 0000-MAIN | First entry from the menu: blank search screen, state not fetched. | L502-516 |
| 0000-MAIN | State `C`/`L`/`F` (not from the list): reset to a fresh search screen. | L517-534 |
| 0000-MAIN | Otherwise: receive and edit input, decide the action, send the screen. | L535-545 |
| COMMON-RETURN | `RETURN TRANSID('CCUP')` with CARDDEMO-COMMAREA + program commarea (old and new card values travel in the commarea). | L546-562 |

### Input receive and edits

| Paragraph | Rule | Message | Source |
|---|---|---|---|
| 1000-PROCESS-INPUTS, 1100-RECEIVE-MAP | RECEIVE MAP. A field equal to `*` or spaces is treated as empty (low-values) for account, card, name, status, month, year. EXPDAY is taken as is (dark protected field, `app/bms/COCRDUP.bms:142`). | - | L564-639 |
| 1200-EDIT-MAP-INPUTS | Details not fetched: edit account then card; both blank sets `No input received`. Edits stop here. | `No input received` | L641-667 |
| 1200-EDIT-MAP-INPUTS | Details fetched: compare `FUNCTION UPPER-CASE` of the new card data with the old; equal = no change (a case-only change of the name is "no change"). No change, or state `N`/`C`, skips the field edits. | `No change detected with respect to values fetched.` | L668-695 |
| 1200-EDIT-MAP-INPUTS | Otherwise state `E`, run name, status, month, year edits; all pass = state `N`. | - | L696-719 |
| 1210-EDIT-ACCOUNT | Blank / spaces / zeros = error. Not NUMERIC = error. Only the first error message is kept (WS-RETURN-MSG-OFF test). | `Account number not provided` | L721-760 |
| 1210-EDIT-ACCOUNT | Not numeric. | `ACCOUNT FILTER,IF SUPPLIED MUST BE A 11 DIGIT NUMBER` | L740-750 |
| 1220-EDIT-CARD | Blank / zeros = error; not NUMERIC = error. | `Card number not provided` | L762-804 |
| 1220-EDIT-CARD | Not numeric. | `CARD ID FILTER,IF SUPPLIED MUST BE A 16 DIGIT NUMBER` | L784-794 |
| 1230-EDIT-NAME | Blank / spaces / zeros = error. | `Card name not provided` | L806-822 |
| 1230-EDIT-NAME | Every A-Z / a-z is converted to space; anything left (digits, apostrophe, hyphen, period) = error. | `Card name can only contain alphabets and spaces` | L823-840 |
| 1240-EDIT-CARDSTATUS | Must be `Y` or `N` (upper case only); blank uses the same message. | `Card Active Status must be Y or N` | L845-875 |
| 1250-EDIT-EXPIRY-MON | Blank/zeros error; otherwise `PIC 9(2)` REDEFINES must be 1-12 (VALID-MONTH, L95). | `Card expiry month must be between 1 and 12` | L877-911 |
| 1260-EDIT-EXPIRY-YEAR | Blank/zeros error; otherwise `PIC 9(4)` REDEFINES must be 1950-2099 (VALID-YEAR, L99). | `Invalid card expiry year` | L913-946 |

- **Assumption:** the month/year range tests are made on a numeric REDEFINES of an alphanumeric field; non-digit input (e.g. ` 5`) is not NUMERIC-tested first, so its behaviour depends on the compiler's handling of invalid zoned data. The port should reject non-digits with the same message.

### Decide action

| Paragraph | Rule | Source |
|---|---|---|
| 2000-DECIDE-ACTION | Not fetched or PF12: if both keys are valid, read the card; found = state `S`. | L948-970 |
| 2000-DECIDE-ACTION | State `S`: valid change = state `N` (prompt F5); error or no change stays `S`. State `E`: stays. | L971-987 |
| 2000-DECIDE-ACTION | State `N` + PF5: write processing; lock error = `L`, rewrite error = `F`, changed by someone else = back to `S` (with the fresh values), otherwise `C`. State `N` without PF5: stays. | L988-1010 |
| 2000-DECIDE-ACTION | State `C`: back to `S`; with no FROM-TRANID the keys are cleared. Any other state: ABEND-CODE `0001`, reason `UNEXPECTED DATA SCENARIO`, ABEND-ROUTINE. | L1011-1033 |

### File access (CARDDAT, key card number `X(16)`)

| Paragraph | Rule | Message | Source |
|---|---|---|---|
| 9000-READ-DATA | Old values saved in the commarea: account and card as entered, CVV, name **converted to upper case**, expiry split from `YYYY-MM-DD`, status. | - | L1343-1374 |
| 9100-GETCARD-BYACCTCARD | `EXEC CICS READ FILE('CARDDAT')` by card number only (no UPDATE); the account number entered is **not** checked against CARD-ACCT-ID. NOTFND flags both keys. | `Did not find cards for this search condition` | L1376-1418 |
| 9100-GETCARD-BYACCTCARD | Other RESP: `File Error: ` + `READ` + ` on ` + file + ` returned RESP ` ... `,RESP2 ` ... | `File Error: ` | L1402-1412, L134-150 |
| 9200-WRITE-PROCESSING | `EXEC CICS READ FILE('CARDDAT') UPDATE` by card number. Any RESP other than NORMAL: | `Could not lock record for update` | L1420-1452 |
| 9300-CHECK-CHANGE-IN-REC | Optimistic check after the lock: CVV, upper-cased name, expiry year/month/day and status must equal the values saved at fetch. Any difference: message, old values refreshed from the file, no rewrite; the record stays locked until the task ends (no UNLOCK in the program). | `Record changed by some one else. Please review` | L1498-1520 |
| 9200-WRITE-PROCESSING | New record: card number, account `CC-ACCT-ID-N`, CVV from CCUP-NEW-CVV-CD, name as typed (not upper-cased), expiry `YYYY-MM-DD` built with STRING from new year, new month and the screen's day, status. `EXEC CICS REWRITE FILE('CARDDAT')`. RESP not NORMAL: | `Update of record failed` | L1461-1496 |

- **Source fact / residual risk:** CCUP-NEW-CVV-CD is never assigned (only declared at L306 and read at L1464); it holds the INITIALIZE value from L586, so the rewritten CVV is not the card's CVV. **Assumption:** spaces moved through the `9(3)` REDEFINES give 000 on z/OS. Must be a recorded keep/fix decision.
- The new account id is whatever was typed in the search field, not CARD-ACCT-ID read from the file (L1463).
- Commit: CICS commits the rewrite at task end (RETURN) or at the SYNCPOINT on exit (L470).

### Screen rules

| Paragraph | Rule | Source |
|---|---|---|
| 3000-SEND-MAP | init, values, info message, attributes, send. | L1035-1050 |
| 3100-SCREEN-INIT | Titles, `CCUP` / `COCRDUPC`, date `MM/DD/YY`, time `HH:MM:SS`. | L1052-1080 |
| 3200-SETUP-SCREEN-VARS | Keys echoed (zero shown blank). Not fetched: detail fields blank. `S`: old values. Changes made: new values (old expiry day). | L1082-1136 |
| 3250-SETUP-INFOMSG | Info line by state: `Please enter Account and Card Number`, `Details of selected card shown above`, `Update card details presented above.`, `Changes validated.Press F5 to save`, `Changes committed to database`, `Changes unsuccessful. Please try again`. | L1138-1166 |
| 3300-SETUP-SCREEN-ATTRS | Not fetched: only keys unprotected. `S`/`E`: keys protected, name/status/month/year unprotected. `N`/`C`: all protected. Cursor on the first field in error; bad fields red, blank required fields show `*` on re-entry. Keys default colour when called from the list. F5 hint bright only when confirmation is pending. | L1168-1322 |
| 3400-SEND-SCREEN | SEND MAP `CCRDUPA` CURSOR ERASE FREEKB. | L1324-1341 |

### Abend handling

| Paragraph | Rule | Source |
|---|---|---|
| ABEND-ROUTINE | Default message `UNEXPECTED ABEND OCCURRED.`, culprit `COCRDUPC`, SEND ABEND-DATA (CSMSG02Y: code `X(4)`, culprit `X(8)`, reason `X(50)`, message `X(72)`, `app/cpy/CSMSG02Y.cpy:21-29`) NOHANDLE ERASE, cancel HANDLE ABEND, `EXEC CICS ABEND ABCODE('9999')`. | L1531-1555 |

Shared procedure copybooks: [CSSTRPFY](CSSTRPFY.md) (COPY L1528; YYYY-STORE-PFKEY).

<!-- BEGIN GENERATED SOURCE FACTS: do not edit below this line -->

## Source facts

Generated by `scripts/business_rules/source_facts.py` from `app/cbl/COCRDUPC.cbl` (1560 lines, online (CICS)). `Lnnn` is a line of `app/cbl/COCRDUPC.cbl`; other citations name their file. Do not edit by hand.

Copybooks: CVCRD01Y (L268), COCOM01Y (L272), DFHBMSCA (L327), DFHAID (L328), COTTL01Y (L332), COCRDUP (L334), CSDAT01Y (L337), CSMSG01Y (L340), CSMSG02Y (L343), CSUSR01Y (L346), CVACT02Y (L353), CVCUS01Y (L359), CSSTRPFY (L1528)

#### Paragraphs

| Paragraph | Lines | Performs / GO TO | Performed by |
|---|---|---|---|
| 0000-MAIN | L367-544 | 9000-READ-DATA THRU 9000-READ-DATA-EXIT, 3000-SEND-MAP THRU 3000-SEND-MAP-EXIT, COMMON-RETURN (GO TO), 1000-PROCESS-INPUTS THRU 1000-PROCESS-INPUTS-EXIT, 2000-DECIDE-ACTION THRU 2000-DECIDE-ACTION-EXIT | - |
| COMMON-RETURN | L546-559 | - | 0000-MAIN |
| 0000-MAIN-EXIT | L560-562 | - | - |
| 1000-PROCESS-INPUTS | L564-573 | 1100-RECEIVE-MAP THRU 1100-RECEIVE-MAP-EXIT, 1200-EDIT-MAP-INPUTS THRU 1200-EDIT-MAP-INPUTS-EXIT | 0000-MAIN |
| 1000-PROCESS-INPUTS-EXIT | L575-577 | - | - |
| 1100-RECEIVE-MAP | L578-636 | - | 1000-PROCESS-INPUTS |
| 1100-RECEIVE-MAP-EXIT | L638-640 | - | - |
| 1200-EDIT-MAP-INPUTS | L641-715 | 1210-EDIT-ACCOUNT THRU 1210-EDIT-ACCOUNT-EXIT, 1220-EDIT-CARD THRU 1220-EDIT-CARD-EXIT, 1200-EDIT-MAP-INPUTS-EXIT (GO TO), 1230-EDIT-NAME THRU 1230-EDIT-NAME-EXIT, 1240-EDIT-CARDSTATUS THRU 1240-EDIT-CARDSTATUS-EXIT, 1250-EDIT-EXPIRY-MON THRU 1250-EDIT-EXPIRY-MON-EXIT, 1260-EDIT-EXPIRY-YEAR THRU 1260-EDIT-EXPIRY-YEAR-EXIT | 1000-PROCESS-INPUTS |
| 1200-EDIT-MAP-INPUTS-EXIT | L717-719 | - | 1200-EDIT-MAP-INPUTS |
| 1210-EDIT-ACCOUNT | L721-756 | 1210-EDIT-ACCOUNT-EXIT (GO TO) | 1200-EDIT-MAP-INPUTS |
| 1210-EDIT-ACCOUNT-EXIT | L758-760 | - | 1210-EDIT-ACCOUNT |
| 1220-EDIT-CARD | L762-800 | 1220-EDIT-CARD-EXIT (GO TO) | 1200-EDIT-MAP-INPUTS |
| 1220-EDIT-CARD-EXIT | L802-804 | - | 1220-EDIT-CARD |
| 1230-EDIT-NAME | L806-840 | 1230-EDIT-NAME-EXIT (GO TO) | 1200-EDIT-MAP-INPUTS |
| 1230-EDIT-NAME-EXIT | L841-843 | - | 1230-EDIT-NAME |
| 1240-EDIT-CARDSTATUS | L845-873 | 1240-EDIT-CARDSTATUS-EXIT (GO TO) | 1200-EDIT-MAP-INPUTS |
| 1240-EDIT-CARDSTATUS-EXIT | L874-876 | - | 1240-EDIT-CARDSTATUS |
| 1250-EDIT-EXPIRY-MON | L877-908 | 1250-EDIT-EXPIRY-MON-EXIT (GO TO) | 1200-EDIT-MAP-INPUTS |
| 1250-EDIT-EXPIRY-MON-EXIT | L910-912 | - | 1250-EDIT-EXPIRY-MON |
| 1260-EDIT-EXPIRY-YEAR | L913-944 | 1260-EDIT-EXPIRY-YEAR-EXIT (GO TO) | 1200-EDIT-MAP-INPUTS |
| 1260-EDIT-EXPIRY-YEAR-EXIT | L945-947 | - | 1260-EDIT-EXPIRY-YEAR |
| 2000-DECIDE-ACTION | L948-1028 | 9000-READ-DATA THRU 9000-READ-DATA-EXIT, 9200-WRITE-PROCESSING THRU 9200-WRITE-PROCESSING-EXIT, ABEND-ROUTINE THRU ABEND-ROUTINE-EXIT | 0000-MAIN |
| 2000-DECIDE-ACTION-EXIT | L1029-1031 | - | - |
| 3000-SEND-MAP | L1035-1046 | 3100-SCREEN-INIT THRU 3100-SCREEN-INIT-EXIT, 3200-SETUP-SCREEN-VARS THRU 3200-SETUP-SCREEN-VARS-EXIT, 3250-SETUP-INFOMSG THRU 3250-SETUP-INFOMSG-EXIT, 3300-SETUP-SCREEN-ATTRS THRU 3300-SETUP-SCREEN-ATTRS-EXIT, 3400-SEND-SCREEN THRU 3400-SEND-SCREEN-EXIT | 0000-MAIN |
| 3000-SEND-MAP-EXIT | L1048-1050 | - | - |
| 3100-SCREEN-INIT | L1052-1076 | - | 3000-SEND-MAP |
| 3100-SCREEN-INIT-EXIT | L1078-1080 | - | - |
| 3200-SETUP-SCREEN-VARS | L1082-1134 | - | 3000-SEND-MAP |
| 3200-SETUP-SCREEN-VARS-EXIT | L1135-1137 | - | - |
| 3250-SETUP-INFOMSG | L1138-1164 | - | 3000-SEND-MAP |
| 3250-SETUP-INFOMSG-EXIT | L1165-1167 | - | - |
| 3300-SETUP-SCREEN-ATTRS | L1168-1318 | - | 3000-SEND-MAP |
| 3300-SETUP-SCREEN-ATTRS-EXIT | L1319-1321 | - | - |
| 3400-SEND-SCREEN | L1324-1337 | - | 3000-SEND-MAP |
| 3400-SEND-SCREEN-EXIT | L1338-1340 | - | - |
| 9000-READ-DATA | L1343-1370 | 9100-GETCARD-BYACCTCARD THRU 9100-GETCARD-BYACCTCARD-EXIT | 0000-MAIN, 2000-DECIDE-ACTION |
| 9000-READ-DATA-EXIT | L1372-1374 | - | - |
| 9100-GETCARD-BYACCTCARD | L1376-1413 | - | 9000-READ-DATA |
| 9100-GETCARD-BYACCTCARD-EXIT | L1415-1417 | - | - |
| 9200-WRITE-PROCESSING | L1420-1493 | 9200-WRITE-PROCESSING-EXIT (GO TO), 9300-CHECK-CHANGE-IN-REC THRU 9300-CHECK-CHANGE-IN-REC-EXIT | 2000-DECIDE-ACTION |
| 9200-WRITE-PROCESSING-EXIT | L1494-1496 | - | 9200-WRITE-PROCESSING, 9300-CHECK-CHANGE-IN-REC |
| 9300-CHECK-CHANGE-IN-REC | L1498-1520 | 9200-WRITE-PROCESSING-EXIT (GO TO) | 9200-WRITE-PROCESSING |
| 9300-CHECK-CHANGE-IN-REC-EXIT | L1521-1529 | - | - |
| ABEND-ROUTINE | L1531-1553 | - | 2000-DECIDE-ACTION |
| ABEND-ROUTINE-EXIT | L1554-1556 | - | - |

#### Messages

| Condition (SET ... TO TRUE) | Field | Text | Defined | Set in |
|---|---|---|---|---|
| WS-NO-INFO-MESSAGE | WS-INFO-MSG | `SPACES LOW-VALUES` | app/cbl/COCRDUPC.cbl:158 | not set |
| FOUND-CARDS-FOR-ACCOUNT | WS-INFO-MSG | `Details of selected card shown above` | app/cbl/COCRDUPC.cbl:160 | 1200-EDIT-MAP-INPUTS L668, 3250-SETUP-INFOMSG L1146, 9100-GETCARD-BYACCTCARD L1394 |
| PROMPT-FOR-SEARCH-KEYS | WS-INFO-MSG | `Please enter Account and Card Number` | app/cbl/COCRDUPC.cbl:162 | 3250-SETUP-INFOMSG L1142, 3250-SETUP-INFOMSG L1144, 3250-SETUP-INFOMSG L1158 |
| PROMPT-FOR-CHANGES | WS-INFO-MSG | `Update card details presented above.` | app/cbl/COCRDUPC.cbl:164 | 3250-SETUP-INFOMSG L1148 |
| PROMPT-FOR-CONFIRMATION | WS-INFO-MSG | `Changes validated.Press F5 to save` | app/cbl/COCRDUPC.cbl:166 | 3250-SETUP-INFOMSG L1150 |
| CONFIRM-UPDATE-SUCCESS | WS-INFO-MSG | `Changes committed to database` | app/cbl/COCRDUPC.cbl:168 | 3250-SETUP-INFOMSG L1152 |
| INFORM-FAILURE | WS-INFO-MSG | `Changes unsuccessful. Please try again` | app/cbl/COCRDUPC.cbl:170 | 3250-SETUP-INFOMSG L1154, 3250-SETUP-INFOMSG L1156 |
| WS-EXIT-MESSAGE | WS-RETURN-MSG | `PF03 pressed.Exiting` | app/cbl/COCRDUPC.cbl:175 | not set |
| WS-PROMPT-FOR-ACCT | WS-RETURN-MSG | `Account number not provided` | app/cbl/COCRDUPC.cbl:177 | 1210-EDIT-ACCOUNT L731 |
| WS-PROMPT-FOR-CARD | WS-RETURN-MSG | `Card number not provided` | app/cbl/COCRDUPC.cbl:179 | 1220-EDIT-CARD L774 |
| WS-PROMPT-FOR-NAME | WS-RETURN-MSG | `Card name not provided` | app/cbl/COCRDUPC.cbl:181 | 1230-EDIT-NAME L817 |
| WS-NAME-MUST-BE-ALPHA | WS-RETURN-MSG | `Card name can only contain alphabets and spaces` | app/cbl/COCRDUPC.cbl:183 | 1230-EDIT-NAME L834 |
| NO-SEARCH-CRITERIA-RECEIVED | WS-RETURN-MSG | `No input received` | app/cbl/COCRDUPC.cbl:185 | 1200-EDIT-MAP-INPUTS L658 |
| NO-CHANGES-DETECTED | WS-RETURN-MSG | `No change detected with respect to values fetched.` | app/cbl/COCRDUPC.cbl:187 | 1200-EDIT-MAP-INPUTS L682 |
| SEARCHED-ACCT-ZEROES | WS-RETURN-MSG | `Account number must be a non zero 11 digit number` | app/cbl/COCRDUPC.cbl:189 | not set |
| SEARCHED-ACCT-NOT-NUMERIC | WS-RETURN-MSG | `Account number must be a non zero 11 digit number` | app/cbl/COCRDUPC.cbl:191 | not set |
| SEARCHED-CARD-NOT-NUMERIC | WS-RETURN-MSG | `Card number if supplied must be a 16 digit number` | app/cbl/COCRDUPC.cbl:193 | not set |
| CARD-STATUS-MUST-BE-YES-NO | WS-RETURN-MSG | `Card Active Status must be Y or N` | app/cbl/COCRDUPC.cbl:195 | 1240-EDIT-CARDSTATUS L856, 1240-EDIT-CARDSTATUS L869 |
| CARD-EXPIRY-MONTH-NOT-VALID | WS-RETURN-MSG | `Card expiry month must be between 1 and 12` | app/cbl/COCRDUPC.cbl:197 | 1250-EDIT-EXPIRY-MON L889, 1250-EDIT-EXPIRY-MON L904 |
| CARD-EXPIRY-YEAR-NOT-VALID | WS-RETURN-MSG | `Invalid card expiry year` | app/cbl/COCRDUPC.cbl:199 | 1260-EDIT-EXPIRY-YEAR L922, 1260-EDIT-EXPIRY-YEAR L940 |
| DID-NOT-FIND-ACCT-IN-CARDXREF | WS-RETURN-MSG | `Did not find this account in cards database` | app/cbl/COCRDUPC.cbl:201 | not set |
| DID-NOT-FIND-ACCTCARD-COMBO | WS-RETURN-MSG | `Did not find cards for this search condition` | app/cbl/COCRDUPC.cbl:203 | 9100-GETCARD-BYACCTCARD L1400 |
| COULD-NOT-LOCK-FOR-UPDATE | WS-RETURN-MSG | `Could not lock record for update` | app/cbl/COCRDUPC.cbl:205 | 9200-WRITE-PROCESSING L1446 |
| DATA-WAS-CHANGED-BEFORE-UPDATE | WS-RETURN-MSG | `Record changed by some one else. Please review` | app/cbl/COCRDUPC.cbl:207 | 9300-CHECK-CHANGE-IN-REC L1511 |
| LOCKED-BUT-UPDATE-FAILED | WS-RETURN-MSG | `Update of record failed` | app/cbl/COCRDUPC.cbl:209 | 9200-WRITE-PROCESSING L1491 |
| XREF-READ-ERROR | WS-RETURN-MSG | `Error reading Card Data File` | app/cbl/COCRDUPC.cbl:211 | not set |
| CODING-TO-BE-DONE | WS-RETURN-MSG | `Looks Good.... so far` | app/cbl/COCRDUPC.cbl:213 | not set |

Literals moved or strung into message/error fields:

| Line | Paragraph | Verb | Target | Text |
|---|---|---|---|---|
| L745 | 1210-EDIT-ACCOUNT | MOVE | WS-RETURN-MSG | `ACCOUNT FILTER,IF SUPPLIED MUST BE A 11 DIGIT NUMBER` |
| L789 | 1220-EDIT-CARD | MOVE | WS-RETURN-MSG | `CARD ID FILTER,IF SUPPLIED MUST BE A 16 DIGIT NUMBER` |
| L1023 | 2000-DECIDE-ACTION | MOVE | ABEND-MSG | `UNEXPECTED DATA SCENARIO` |
| L1407 | 9100-GETCARD-BYACCTCARD | MOVE | ERROR-OPNAME | `READ` |
| L1534 | ABEND-ROUTINE | MOVE | ABEND-MSG | `UNEXPECTED ABEND OCCURRED.` |

#### File I/O

| Line | Paragraph | Operation | File / dataset | Key (RIDFLD) | Record | Options | RESP |
|---|---|---|---|---|---|---|---|
| L1382 | 9100-GETCARD-BYACCTCARD | CICS READ | LIT-CARDFILENAME = 'CARDDAT' | WS-CARD-RID-CARDNUM len LENGTH OF WS-CARD-RID-CARDNUM | CARD-RECORD | - | WS-RESP-CD |
| L1427 | 9200-WRITE-PROCESSING | CICS READ | LIT-CARDFILENAME = 'CARDDAT' | WS-CARD-RID-CARDNUM len LENGTH OF WS-CARD-RID-CARDNUM | CARD-RECORD | UPDATE | WS-RESP-CD |
| L1477 | 9200-WRITE-PROCESSING | CICS REWRITE | LIT-CARDFILENAME = 'CARDDAT' | - | CARD-UPDATE-RECORD | - | WS-RESP-CD |

#### CICS program control and terminal I/O

| Line | Paragraph | Command | Options |
|---|---|---|---|
| L370 | 0000-MAIN | HANDLE | ABEND LABEL(ABEND-ROUTINE) |
| L469 | 0000-MAIN | SYNCPOINT |  |
| L473 | 0000-MAIN | XCTL | PROGRAM(CDEMO-TO-PROGRAM) COMMAREA(CARDDEMO-COMMAREA) |
| L554 | COMMON-RETURN | RETURN | TRANSID(LIT-THISTRANID) COMMAREA(WS-COMMAREA) LENGTH(LENGTH OF WS-COMMAREA) |
| L579 | 1100-RECEIVE-MAP | RECEIVE | MAP(LIT-THISMAP) MAPSET(LIT-THISMAPSET) INTO(CCRDUPAI) |
| L1329 | 3400-SEND-SCREEN | SEND | MAP(CCARD-NEXT-MAP) MAPSET(CCARD-NEXT-MAPSET) FROM(CCRDUPAO) CURSOR ERASE FREEKB |
| L1539 | ABEND-ROUTINE | SEND | FROM(ABEND-DATA) LENGTH(LENGTH OF ABEND-DATA) ERASE |
| L1546 | ABEND-ROUTINE | HANDLE | ABEND CANCEL |
| L1550 | ABEND-ROUTINE | ABEND | ABCODE('9999') |

#### Calls, abend and return-code handling

| Line | Paragraph | Statement |
|---|---|---|
| L370 | 0000-MAIN | `EXEC CICS HANDLE ABEND LABEL(ABEND-ROUTINE) END-EXEC` |
| L1021 | 2000-DECIDE-ACTION | `MOVE '0001' TO ABEND-CODE` |
| L1546 | ABEND-ROUTINE | `EXEC CICS HANDLE ABEND CANCEL END-EXEC` |
| L1550 | ABEND-ROUTINE | `EXEC CICS ABEND ABCODE('9999') END-EXEC` |

#### Screen `COCRDUP` (`app/bms/COCRDUP.bms`)

Maps: CCRDUPA (line 25, SIZE=(24,80))

Named fields (unnamed DFHMDF literals are labels):

| Field | BMS line | POS | LEN | ATTRB | Colour / HILIGHT | Initial / PICIN / PICOUT |
|---|---|---|---|---|---|---|
| TRNNAME | 34 | (1,7) | 4 | ASKIP,FSET,NORM | BLUE | - |
| TITLE01 | 38 | (1,21) | 40 | ASKIP,NORM | YELLOW | - |
| CURDATE | 47 | (1,71) | 8 | ASKIP,NORM | BLUE | 'mm/dd/yy' |
| PGMNAME | 57 | (2,7) | 8 | ASKIP,NORM | BLUE | - |
| TITLE02 | 61 | (2,21) | 40 | ASKIP,NORM | YELLOW | - |
| CURTIME | 70 | (2,71) | 8 | ASKIP,NORM | BLUE | 'hh:mm:ss' |
| ACCTSID | 84 | (7,45) | 11 | FSET,IC,NORM,PROT | DEFAULT UNDERLINE | - |
| CARDSID | 96 | (8,45) | 16 | FSET,NORM,UNPROT | DEFAULT UNDERLINE | - |
| CRDNAME | 107 | (11,25) | 50 | UNPROT | UNDERLINE | - |
| CRDSTCD | 117 | (13,25) | 1 | UNPROT | UNDERLINE | - |
| EXPMON | 127 | (15,25) | 2 | UNPROT | UNDERLINE | - |
| EXPYEAR | 135 | (15,30) | 4 | UNPROT | UNDERLINE | - |
| EXPDAY | 142 | (15,36) | 2 | DRK,FSET,PROT | OFF | - |
| INFOMSG | 149 | (20,25) | 40 | PROT | NEUTRAL OFF | - |
| ERRMSG | 154 | (23,1) | 80 | ASKIP,BRT,FSET | RED | - |
| FKEYS | 158 | (24,1) | 21 | ASKIP,NORM | YELLOW | 'ENTER=Process F3=Exit' |
| FKEYSC | 163 | (24,23) | 18 | ASKIP,DRK | YELLOW | 'F5=Save F12=Cancel' |

Screen labels: `Tran:` ((1,1), line 29); `Date:` ((1,65), line 42); `Prog:` ((2,1), line 52); `Time:` ((2,65), line 65); `Update Credit Card Details` ((4,30), line 75); `Account Number    :` ((7,23), line 79); `Card Number       :` ((8,23), line 91); `Name on card      :` ((11,4), line 103); `Card Active Y/N   :` ((13,4), line 113); `Expiry Date       :` ((15,4), line 123); `/` ((15,28), line 132)

Program-side attribute, colour and cursor settings on map fields:

| Line | Paragraph | Field | Setting | Value |
|---|---|---|---|---|
| L1174 | 3300-SETUP-SCREEN-ATTRS | ACCTSID | attribute | DFHBMFSE |
| L1174 | 3300-SETUP-SCREEN-ATTRS | CARDSID | attribute | DFHBMFSE |
| L1176 | 3300-SETUP-SCREEN-ATTRS | CRDNAME | attribute | DFHBMPRF |
| L1176 | 3300-SETUP-SCREEN-ATTRS | CRDSTCD | attribute | DFHBMPRF |
| L1176 | 3300-SETUP-SCREEN-ATTRS | EXPMON | attribute | DFHBMPRF |
| L1176 | 3300-SETUP-SCREEN-ATTRS | EXPYEAR | attribute | DFHBMPRF |
| L1183 | 3300-SETUP-SCREEN-ATTRS | ACCTSID | attribute | DFHBMPRF |
| L1183 | 3300-SETUP-SCREEN-ATTRS | CARDSID | attribute | DFHBMPRF |
| L1186 | 3300-SETUP-SCREEN-ATTRS | CRDNAME | attribute | DFHBMFSE |
| L1186 | 3300-SETUP-SCREEN-ATTRS | CRDSTCD | attribute | DFHBMFSE |
| L1186 | 3300-SETUP-SCREEN-ATTRS | EXPMON | attribute | DFHBMFSE |
| L1186 | 3300-SETUP-SCREEN-ATTRS | EXPYEAR | attribute | DFHBMFSE |
| L1193 | 3300-SETUP-SCREEN-ATTRS | ACCTSID | attribute | DFHBMPRF |
| L1193 | 3300-SETUP-SCREEN-ATTRS | CARDSID | attribute | DFHBMPRF |
| L1193 | 3300-SETUP-SCREEN-ATTRS | CRDNAME | attribute | DFHBMPRF |
| L1193 | 3300-SETUP-SCREEN-ATTRS | CRDSTCD | attribute | DFHBMPRF |
| L1193 | 3300-SETUP-SCREEN-ATTRS | EXPMON | attribute | DFHBMPRF |
| L1193 | 3300-SETUP-SCREEN-ATTRS | EXPYEAR | attribute | DFHBMPRF |
| L1201 | 3300-SETUP-SCREEN-ATTRS | ACCTSID | attribute | DFHBMFSE |
| L1201 | 3300-SETUP-SCREEN-ATTRS | CARDSID | attribute | DFHBMFSE |
| L1203 | 3300-SETUP-SCREEN-ATTRS | CRDNAME | attribute | DFHBMPRF |
| L1203 | 3300-SETUP-SCREEN-ATTRS | CRDSTCD | attribute | DFHBMPRF |
| L1203 | 3300-SETUP-SCREEN-ATTRS | EXPMON | attribute | DFHBMPRF |
| L1203 | 3300-SETUP-SCREEN-ATTRS | EXPYEAR | attribute | DFHBMPRF |
| L1214 | 3300-SETUP-SCREEN-ATTRS | CRDNAME | cursor (length -1) | -1 |
| L1217 | 3300-SETUP-SCREEN-ATTRS | ACCTSID | cursor (length -1) | -1 |
| L1220 | 3300-SETUP-SCREEN-ATTRS | CARDSID | cursor (length -1) | -1 |
| L1223 | 3300-SETUP-SCREEN-ATTRS | CRDNAME | cursor (length -1) | -1 |
| L1226 | 3300-SETUP-SCREEN-ATTRS | CRDSTCD | cursor (length -1) | -1 |
| L1229 | 3300-SETUP-SCREEN-ATTRS | EXPMON | cursor (length -1) | -1 |
| L1232 | 3300-SETUP-SCREEN-ATTRS | EXPYEAR | cursor (length -1) | -1 |
| L1234 | 3300-SETUP-SCREEN-ATTRS | ACCTSID | cursor (length -1) | -1 |
| L1239 | 3300-SETUP-SCREEN-ATTRS | ACCTSID | colour | DFHDFCOL |
| L1240 | 3300-SETUP-SCREEN-ATTRS | CARDSID | colour | DFHDFCOL |
| L1244 | 3300-SETUP-SCREEN-ATTRS | ACCTSID | colour | DFHRED |
| L1250 | 3300-SETUP-SCREEN-ATTRS | ACCTSID | colour | DFHRED |
| L1254 | 3300-SETUP-SCREEN-ATTRS | CARDSID | colour | DFHRED |
| L1260 | 3300-SETUP-SCREEN-ATTRS | CARDSID | colour | DFHRED |
| L1265 | 3300-SETUP-SCREEN-ATTRS | CRDNAME | colour | DFHRED |
| L1271 | 3300-SETUP-SCREEN-ATTRS | CRDNAME | colour | DFHRED |
| L1276 | 3300-SETUP-SCREEN-ATTRS | CRDSTCD | colour | DFHRED |
| L1282 | 3300-SETUP-SCREEN-ATTRS | CRDSTCD | colour | DFHRED |
| L1285 | 3300-SETUP-SCREEN-ATTRS | EXPDAY | colour | DFHBMDAR |
| L1289 | 3300-SETUP-SCREEN-ATTRS | EXPMON | colour | DFHRED |
| L1295 | 3300-SETUP-SCREEN-ATTRS | EXPMON | colour | DFHRED |
| L1300 | 3300-SETUP-SCREEN-ATTRS | EXPYEAR | colour | DFHRED |
| L1306 | 3300-SETUP-SCREEN-ATTRS | EXPYEAR | colour | DFHRED |
| L1310 | 3300-SETUP-SCREEN-ATTRS | INFOMSG | attribute | DFHBMDAR |
| L1312 | 3300-SETUP-SCREEN-ATTRS | INFOMSG | attribute | DFHBMBRY |
| L1316 | 3300-SETUP-SCREEN-ATTRS | FKEYSC | attribute | DFHBMBRY |
