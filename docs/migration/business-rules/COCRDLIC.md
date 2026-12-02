# COCRDLIC business rules

Credit card list (transaction `CCLI`, mapset `COCRDLI` map `CCRDLIA`, L179-186). Browses the card file
`CARDDAT` 7 rows per page, optionally filtered by account and/or card number, and hands a selected row to
card view (`COCRDSLC`, action `S`) or card update (`COCRDUPC`, action `U`). Read-only: no READ UPDATE,
REWRITE, WRITE or DELETE.

## Business rules

### Entry, keys and navigation

| Paragraph | Rule | Source |
|---|---|---|
| 0000-MAIN | No commarea (EIBCALEN 0): initialise CARDDEMO-COMMAREA and the program commarea, user type set to USER, first page, last-page-not-shown. Otherwise split DFHCOMMAREA into CARDDEMO-COMMAREA and WS-THIS-PROGCOMMAREA (last/first card key, page number, next-page flag). | L315-332 |
| 0000-MAIN | Arriving from another program (PGM-ENTER and FROM-PROGRAM not COCRDLIC) resets the program commarea and starts at page 1. | L336-343 |
| 0000-MAIN | The map is received and edited only when this program sent it (EIBCALEN > 0 and FROM-PROGRAM = COCRDLIC). | L357-362 |
| 0000-MAIN | Valid keys: ENTER, PF3, PF7, PF8. **Any other key is silently treated as ENTER** (no "invalid key" message). | L370-380 |
| 0000-MAIN | PF3 from this screen: XCTL to `COMEN01C` (menu) with the commarea; message `PF03 PRESSED.EXITING` is set but not shown. | L384-407 |
| 0000-MAIN | Any key other than PF8 resets the last-page-shown flag. | L410-414 |
| 0000-MAIN | Input error: redisplay; the browse is re-run from the start key only when neither filter is in error. | L419-438 |
| 0000-MAIN | PF7 on page 1, PF3 re-entry or arrival from another program: browse forward from WS-CA-FIRST-CARD-NUM (page 1 starts at the lowest key). | L439-485 |
| 0000-MAIN | PF8 when a next page exists: browse forward from WS-CA-LAST-CARD-NUM, page number + 1. PF8 with no next page falls to WHEN OTHER and re-shows the current page. | L486-500, L572-585 |
| 0000-MAIN | PF7 not on page 1: page number - 1, browse backwards from WS-CA-FIRST-CARD-NUM. | L501-516 |
| 0000-MAIN | ENTER with `S` on row *n*: CDEMO-ACCT-ID / CDEMO-CARD-NUM = row *n*, XCTL `COCRDSLC`. ENTER with `U`: same, XCTL `COCRDUPC`. | L517-571 |
| COMMON-RETURN | `EXEC CICS RETURN TRANSID('CCLI')` with CARDDEMO-COMMAREA + program commarea (pseudo-conversational). | L604-620 |

### Input edits (in order)

| Paragraph | Field | Rule | Message | Source |
|---|---|---|---|---|
| 2200-EDIT-INPUTS | - | Reset to INPUT-OK and selection rows unprotected, then account, card, selection edits. | - | L985-1000 |
| 2210-EDIT-ACCOUNT | ACCTSID (CC-ACCT-ID `X(11)`) | Low-values, spaces or all zeros = no filter (CDEMO-ACCT-ID 0). Not NUMERIC = error, selection rows protected, CDEMO-ACCT-ID 0. Otherwise the filter is valid. | `ACCOUNT FILTER,IF SUPPLIED MUST BE A 11 DIGIT NUMBER` | L1003-1033 |
| 2220-EDIT-CARD | CARDSID (CC-CARD-NUM `X(16)`) | Same rules; the message is set only if no earlier message (account error wins). | `CARD ID FILTER,IF SUPPLIED MUST BE A 16 DIGIT NUMBER` | L1036-1070 |
| 2250-EDIT-ARRAY | CRDSEL1-7 | Skipped if a filter is in error. More than one `S`/`U` across the 7 rows = error; every row holding S or U is flagged. | `PLEASE SELECT ONLY ONE RECORD TO VIEW OR UPDATE` | L1073-1096 |
| 2250-EDIT-ARRAY | CRDSEL1-7 | Each row: `S` or `U` selects that row (I-SELECTED); space/low-values is blank; any other character = error on that row. Lower-case `s`/`u` are not accepted. | `INVALID ACTION CODE` | L1097-1120 |

- **Assumption:** a NUMERIC test on a partly filled field fails on its trailing spaces, so a filter with fewer than 11 (16) digits is rejected; that is what the message wording says.

### Browse (file CARDDAT, key card number)

| Paragraph | Rule | Source |
|---|---|---|
| 9000-READ-FORWARD | STARTBR CARDDAT GTEQ on WS-CARD-RID-CARDNUM, READNEXT until 7 rows kept. NORMAL and DUPREC are both treated as a record. | L1123-1160 |
| 9500-FILTER-RECORDS | A record is kept unless the account filter is valid and CARD-ACCT-ID differs, or the card filter is valid and CARD-NUM differs. The filter is applied while scanning the whole file by card number; the alternate path `CARDAIX` (L215-217) is never used. | L1382-1410 |
| 9000-READ-FORWARD | Row = account id, card number, active status. Row 1 is saved as the page's first key; page number 0 becomes 1. After the 7th row one more READNEXT decides whether a next page exists and that record's key becomes WS-CA-LAST-CARD-NUM; **this look-ahead record is not filtered**, so with a filter "next page" can be offered when no further match exists. | L1162-1214 |
| 9000-READ-FORWARD | ENDFILE: no next page, message `NO MORE RECORDS TO SHOW` if none set; on page 1 with no row kept the message becomes `NO RECORDS FOUND FOR THIS SEARCH CONDITION.`. Other RESP: stop and show the file error message. ENDBR at the end. | L1215-1262 |
| 9100-READ-BACKWARDS | STARTBR GTEQ on the current first key, one READPREV to step over it, then READPREV filling rows 7 down to 1 (filtered by 9500), the last one read becomes the new first key. | L1264-1379 |
| (all browse paragraphs) 9000-READ-FORWARD, 9100-READ-BACKWARDS | File error text: `File Error:` + operation (`READ`) + ` on ` + file + ` returned RESP ` + RESP + `,RESP2 ` + RESP2. | L1226-1230, L154-171 |

- WS-CA-SCREEN-NUM is `PIC 9(1)` (L237): ADD 1 on page 9 truncates to 0 (no ON SIZE ERROR, L492); the page number displayed wraps. **Assumption:** never reached with the sample data (fewer than 64 cards).

### Screen rules

| Paragraph | Rule | Source |
|---|---|---|
| 1000-SEND-MAP | Builds the screen in order: init, rows, row attributes, filter attributes, message, send. | L624-641 |
| 1100-SCREEN-INIT | Clears the map, titles from COTTL01Y, transaction `CCLI`, program `COCRDLIC`, date `MM/DD/YY`, time `HH:MM:SS`, page number, info message cleared. | L642-676 |
| 1200-SCREEN-ARRAY-INIT | Rows 1-7: selection, account, card number, status; empty rows stay blank. | L678-747 |
| 1250-SETUP-ARRAY-ATTRIBS | Selection field protected when the row is empty or a filter is in error; otherwise unprotected with FSET. A flagged row is red; row 1 also shows `*` when its selection is blank, rows 2-7 get the cursor instead. | L748-836 |
| 1300-SETUP-SCREEN-ATTRS | Filters are echoed back (valid or invalid); a bad filter is red with the cursor on it; when input is OK the cursor goes to the account filter. | L837-893 |
| 1400-SETUP-MESSAGE | PF7 on page 1: `NO PREVIOUS PAGES TO DISPLAY`. PF8 with no next page after the last page was shown: `NO MORE PAGES TO DISPLAY`. Otherwise the info line `TYPE S FOR DETAIL, U TO UPDATE ANY RECORD` (neutral colour) unless there were no records. | L895-936 |
| 1500-SEND-SCREEN | SEND MAP `CCRDLIA` ERASE CURSOR FREEKB. | L938-949 |
| 2000-RECEIVE-MAP, 2100-RECEIVE-SCREEN | RECEIVE MAP into CCRDLIAI, then edit. | L951-983 |
| SEND-PLAIN-TEXT, SEND-LONG-TEXT | Debug helpers: SEND TEXT then RETURN; not reached in the normal flow. | L1422-1453 |

- BMS: ACCTSID is unprotected with the initial cursor (`app/bms/COCRDLI.bms:89`), CARDSID unprotected (`app/bms/COCRDLI.bms:101`), selection fields defined protected and opened by the program (`app/bms/COCRDLI.bms:140`). Field lengths and positions are in the source facts below.

### Abend and RESP handling

- No HANDLE ABEND and no ABEND calls: every CICS error is shown on the screen as the file error text; the transaction never abends on its own.

Shared procedure copybooks: [CSSTRPFY](CSSTRPFY.md) (COPY L1416; YYYY-STORE-PFKEY).

<!-- BEGIN GENERATED SOURCE FACTS: do not edit below this line -->

## Source facts

Generated by `scripts/business_rules/source_facts.py` from `app/cbl/COCRDLIC.cbl` (1459 lines, online (CICS)). `Lnnn` is a line of `app/cbl/COCRDLIC.cbl`; other citations name their file. Do not edit by hand.

Copybooks: CVCRD01Y (L221), COCOM01Y (L227), DFHBMSCA (L267), DFHAID (L268), COTTL01Y (L272), COCRDLI (L276), CSDAT01Y (L279), CSMSG01Y (L281), CSUSR01Y (L285), CVACT02Y (L290), CSSTRPFY (L1416)

#### Paragraphs

| Paragraph | Lines | Performs / GO TO | Performed by |
|---|---|---|---|
| 0000-MAIN | L298-602 | 2000-RECEIVE-MAP THRU 2000-RECEIVE-MAP-EXIT, 9000-READ-FORWARD THRU 9000-READ-FORWARD-EXIT, 1000-SEND-MAP THRU 1000-SEND-MAP, COMMON-RETURN (GO TO), 1000-SEND-MAP THRU 1000-SEND-MAP-EXIT, 9100-READ-BACKWARDS THRU 9100-READ-BACKWARDS-EXIT | - |
| COMMON-RETURN | L604-620 | - | 0000-MAIN |
| 0000-MAIN-EXIT | L621-623 | - | - |
| 1000-SEND-MAP | L624-637 | 1100-SCREEN-INIT THRU 1100-SCREEN-INIT-EXIT, 1200-SCREEN-ARRAY-INIT THRU 1200-SCREEN-ARRAY-INIT-EXIT, 1250-SETUP-ARRAY-ATTRIBS THRU 1250-SETUP-ARRAY-ATTRIBS-EXIT, 1300-SETUP-SCREEN-ATTRS THRU 1300-SETUP-SCREEN-ATTRS-EXIT, 1400-SETUP-MESSAGE THRU 1400-SETUP-MESSAGE-EXIT, 1500-SEND-SCREEN THRU 1500-SEND-SCREEN-EXIT | 0000-MAIN |
| 1000-SEND-MAP-EXIT | L639-641 | - | - |
| 1100-SCREEN-INIT | L642-672 | - | 1000-SEND-MAP |
| 1100-SCREEN-INIT-EXIT | L674-676 | - | - |
| 1200-SCREEN-ARRAY-INIT | L678-743 | - | 1000-SEND-MAP |
| 1200-SCREEN-ARRAY-INIT-EXIT | L745-747 | - | - |
| 1250-SETUP-ARRAY-ATTRIBS | L748-832 | - | 1000-SEND-MAP |
| 1250-SETUP-ARRAY-ATTRIBS-EXIT | L834-836 | - | - |
| 1300-SETUP-SCREEN-ATTRS | L837-889 | - | 1000-SEND-MAP |
| 1300-SETUP-SCREEN-ATTRS-EXIT | L890-892 | - | - |
| 1400-SETUP-MESSAGE | L895-932 | - | 1000-SEND-MAP |
| 1400-SETUP-MESSAGE-EXIT | L933-935 | - | - |
| 1500-SEND-SCREEN | L938-947 | - | 1000-SEND-MAP |
| 1500-SEND-SCREEN-EXIT | L948-950 | - | - |
| 2000-RECEIVE-MAP | L951-957 | 2100-RECEIVE-SCREEN THRU 2100-RECEIVE-SCREEN-EXIT, 2200-EDIT-INPUTS THRU 2200-EDIT-INPUTS-EXIT | 0000-MAIN |
| 2000-RECEIVE-MAP-EXIT | L959-961 | - | - |
| 2100-RECEIVE-SCREEN | L962-979 | - | 2000-RECEIVE-MAP |
| 2100-RECEIVE-SCREEN-EXIT | L981-983 | - | - |
| 2200-EDIT-INPUTS | L985-997 | 2210-EDIT-ACCOUNT THRU 2210-EDIT-ACCOUNT-EXIT, 2220-EDIT-CARD THRU 2220-EDIT-CARD-EXIT, 2250-EDIT-ARRAY THRU 2250-EDIT-ARRAY-EXIT | 2000-RECEIVE-MAP |
| 2200-EDIT-INPUTS-EXIT | L999-1001 | - | - |
| 2210-EDIT-ACCOUNT | L1003-1030 | 2210-EDIT-ACCOUNT-EXIT (GO TO) | 2200-EDIT-INPUTS |
| 2210-EDIT-ACCOUNT-EXIT | L1032-1034 | - | 2210-EDIT-ACCOUNT |
| 2220-EDIT-CARD | L1036-1067 | 2220-EDIT-CARD-EXIT (GO TO) | 2200-EDIT-INPUTS |
| 2220-EDIT-CARD-EXIT | L1069-1071 | - | 2220-EDIT-CARD |
| 2250-EDIT-ARRAY | L1073-1117 | 2250-EDIT-ARRAY-EXIT (GO TO) | 2200-EDIT-INPUTS |
| 2250-EDIT-ARRAY-EXIT | L1119-1121 | - | 2250-EDIT-ARRAY |
| 9000-READ-FORWARD | L1123-1260 | 9500-FILTER-RECORDS THRU 9500-FILTER-RECORDS-EXIT | 0000-MAIN |
| 9000-READ-FORWARD-EXIT | L1261-1263 | - | - |
| 9100-READ-BACKWARDS | L1264-1372 | 9100-READ-BACKWARDS-EXIT (GO TO), 9500-FILTER-RECORDS THRU 9500-FILTER-RECORDS-EXIT | 0000-MAIN |
| 9100-READ-BACKWARDS-EXIT | L1374-1380 | - | 9100-READ-BACKWARDS |
| 9500-FILTER-RECORDS | L1382-1407 | 9500-FILTER-RECORDS-EXIT (GO TO) | 9000-READ-FORWARD, 9100-READ-BACKWARDS |
| 9500-FILTER-RECORDS-EXIT | L1409-1417 | - | 9500-FILTER-RECORDS |
| SEND-PLAIN-TEXT | L1422-1432 | - | - |
| SEND-PLAIN-TEXT-EXIT | L1433-1435 | - | - |
| SEND-LONG-TEXT | L1441-1451 | - | - |
| SEND-LONG-TEXT-EXIT | L1452-1454 | - | - |

#### Messages

| Condition (SET ... TO TRUE) | Field | Text | Defined | Set in |
|---|---|---|---|---|
| WS-ROW-SELECT-ERROR | WS-ROW-CRDSELECT-ERROR | `1` | app/cbl/COCRDLIC.cbl:88 | not set |
| WS-NO-INFO-MESSAGE | WS-INFO-MSG | `SPACES LOW-VALUES` | app/cbl/COCRDLIC.cbl:113 | 1100-SCREEN-INIT L669, 1400-SETUP-MESSAGE L921 |
| WS-INFORM-REC-ACTIONS | WS-INFO-MSG | `TYPE S FOR DETAIL, U TO UPDATE ANY RECORD` | app/cbl/COCRDLIC.cbl:115 | 1400-SETUP-MESSAGE L912, 1400-SETUP-MESSAGE L919 |
| WS-EXIT-MESSAGE | WS-ERROR-MSG | `PF03 PRESSED.EXITING` | app/cbl/COCRDLIC.cbl:119 | 0000-MAIN L396 |
| WS-NO-RECORDS-FOUND | WS-ERROR-MSG | `NO RECORDS FOUND FOR THIS SEARCH CONDITION.` | app/cbl/COCRDLIC.cbl:121 | 9000-READ-FORWARD L1244 |
| WS-MORE-THAN-1-ACTION | WS-ERROR-MSG | `PLEASE SELECT ONLY ONE RECORD TO VIEW OR UPDATE` | app/cbl/COCRDLIC.cbl:123 | 2250-EDIT-ARRAY L1086 |
| WS-INVALID-ACTION-CODE | WS-ERROR-MSG | `INVALID ACTION CODE` | app/cbl/COCRDLIC.cbl:125 | 2250-EDIT-ARRAY L1112 |

Literals moved or strung into message/error fields:

| Line | Paragraph | Verb | Target | Text |
|---|---|---|---|---|
| L903 | 1400-SETUP-MESSAGE | MOVE | WS-ERROR-MSG | `NO PREVIOUS PAGES TO DISPLAY` |
| L908 | 1400-SETUP-MESSAGE | MOVE | WS-ERROR-MSG | `NO MORE PAGES TO DISPLAY` |
| L1022 | 2210-EDIT-ACCOUNT | MOVE | WS-ERROR-MSG | `ACCOUNT FILTER,IF SUPPLIED MUST BE A 11 DIGIT NUMBER` |
| L1058 | 2220-EDIT-CARD | MOVE | WS-ERROR-MSG | `CARD ID FILTER,IF SUPPLIED MUST BE A 16 DIGIT NUMBER` |
| L1219 | 9000-READ-FORWARD | MOVE | WS-ERROR-MSG | `NO MORE RECORDS TO SHOW` |
| L1226 | 9000-READ-FORWARD | MOVE | ERROR-OPNAME | `READ` |
| L1239 | 9000-READ-FORWARD | MOVE | WS-ERROR-MSG | `NO MORE RECORDS TO SHOW` |
| L1250 | 9000-READ-FORWARD | MOVE | ERROR-OPNAME | `READ` |
| L1312 | 9100-READ-BACKWARDS | MOVE | ERROR-OPNAME | `READ` |
| L1365 | 9100-READ-BACKWARDS | MOVE | ERROR-OPNAME | `READ` |

#### File I/O

| Line | Paragraph | Operation | File / dataset | Key (RIDFLD) | Record | Options | RESP |
|---|---|---|---|---|---|---|---|
| L1129 | 9000-READ-FORWARD | CICS STARTBR | LIT-CARD-FILE = 'CARDDAT' | WS-CARD-RID-CARDNUM len LENGTH OF WS-CARD-RID-CARDNUM | - | GTEQ | WS-RESP-CD |
| L1146 | 9000-READ-FORWARD | CICS READNEXT | LIT-CARD-FILE = 'CARDDAT' | WS-CARD-RID-CARDNUM len LENGTH OF WS-CARD-RID-CARDNUM | CARD-RECORD | - | WS-RESP-CD |
| L1197 | 9000-READ-FORWARD | CICS READNEXT | LIT-CARD-FILE = 'CARDDAT' | WS-CARD-RID-CARDNUM len LENGTH OF WS-CARD-RID-CARDNUM | CARD-RECORD | - | WS-RESP-CD |
| L1258 | 9000-READ-FORWARD | CICS ENDBR | LIT-CARD-FILE = 'CARDDAT' | - | - | - | - |
| L1273 | 9100-READ-BACKWARDS | CICS STARTBR | LIT-CARD-FILE = 'CARDDAT' | WS-CARD-RID-CARDNUM len LENGTH OF WS-CARD-RID-CARDNUM | - | GTEQ | WS-RESP-CD |
| L1294 | 9100-READ-BACKWARDS | CICS READPREV | LIT-CARD-FILE = 'CARDDAT' | WS-CARD-RID-CARDNUM len LENGTH OF WS-CARD-RID-CARDNUM | CARD-RECORD | - | WS-RESP-CD |
| L1322 | 9100-READ-BACKWARDS | CICS READPREV | LIT-CARD-FILE = 'CARDDAT' | WS-CARD-RID-CARDNUM len LENGTH OF WS-CARD-RID-CARDNUM | CARD-RECORD | - | WS-RESP-CD |
| L1375 | 9100-READ-BACKWARDS-EXIT | CICS ENDBR | LIT-CARD-FILE = 'CARDDAT' | - | - | - | - |

#### CICS program control and terminal I/O

| Line | Paragraph | Command | Options |
|---|---|---|---|
| L402 | 0000-MAIN | XCTL | PROGRAM(LIT-MENUPGM) COMMAREA(CARDDEMO-COMMAREA) |
| L538 | 0000-MAIN | XCTL | PROGRAM(CCARD-NEXT-PROG) COMMAREA(CARDDEMO-COMMAREA) |
| L566 | 0000-MAIN | XCTL | PROGRAM(CCARD-NEXT-PROG) COMMAREA(CARDDEMO-COMMAREA) |
| L615 | COMMON-RETURN | RETURN | TRANSID(LIT-THISTRANID) COMMAREA(WS-COMMAREA) LENGTH(LENGTH OF WS-COMMAREA) |
| L939 | 1500-SEND-SCREEN | SEND | MAP(LIT-THISMAP) MAPSET(LIT-THISMAPSET) FROM(CCRDLIAO) CURSOR ERASE FREEKB |
| L963 | 2100-RECEIVE-SCREEN | RECEIVE | MAP(LIT-THISMAP) MAPSET(LIT-THISMAPSET) INTO(CCRDLIAI) |
| L1423 | SEND-PLAIN-TEXT | SEND | TEXT FROM(WS-ERROR-MSG) LENGTH(LENGTH OF WS-ERROR-MSG) ERASE FREEKB |
| L1430 | SEND-PLAIN-TEXT | RETURN |  |
| L1442 | SEND-LONG-TEXT | SEND | TEXT FROM(WS-LONG-MSG) LENGTH(LENGTH OF WS-LONG-MSG) ERASE FREEKB |
| L1449 | SEND-LONG-TEXT | RETURN |  |

#### Arithmetic

| Line | Paragraph | Statement | Receiving field: PIC | ROUNDED | ON SIZE ERROR |
|---|---|---|---|---|---|
| L492 | 0000-MAIN | `ADD +1 TO WS-CA-SCREEN-NUM` | WS-CA-SCREEN-NUM: 9(1) | no | no |
| L508 | 0000-MAIN | `SUBTRACT 1 FROM WS-CA-SCREEN-NUM` | WS-CA-SCREEN-NUM: 9(1) | no | no |
| L1163 | 9000-READ-FORWARD | `ADD 1 TO WS-SCRN-COUNTER` | WS-SCRN-COUNTER: S9(4) COMP | no | no |
| L1178 | 9000-READ-FORWARD | `ADD +1 TO WS-CA-SCREEN-NUM` | WS-CA-SCREEN-NUM: 9(1) | no | no |
| L1284 | 9100-READ-BACKWARDS | `COMPUTE WS-SCRN-COUNTER = WS-MAX-SCREEN-LINES + 1` | WS-SCRN-COUNTER: S9(4) COMP | no | no |
| L1307 | 9100-READ-BACKWARDS | `SUBTRACT 1 FROM WS-SCRN-COUNTER` | WS-SCRN-COUNTER: S9(4) COMP | no | no |
| L1346 | 9100-READ-BACKWARDS | `SUBTRACT 1 FROM WS-SCRN-COUNTER` | WS-SCRN-COUNTER: S9(4) COMP | no | no |

#### Screen `COCRDLI` (`app/bms/COCRDLI.bms`)

Maps: CCRDLIA (line 25, SIZE=(24,80))

Named fields (unnamed DFHMDF literals are labels):

| Field | BMS line | POS | LEN | ATTRB | Colour / HILIGHT | Initial / PICIN / PICOUT |
|---|---|---|---|---|---|---|
| TRNNAME | 34 | (1,7) | 4 | ASKIP,FSET,NORM | BLUE | - |
| TITLE01 | 38 | (1,21) | 40 | ASKIP,NORM | YELLOW | - |
| CURDATE | 47 | (1,71) | 8 | ASKIP,NORM | BLUE | 'mm/dd/yy' |
| PGMNAME | 57 | (2,7) | 8 | ASKIP,NORM | BLUE | - |
| TITLE02 | 61 | (2,21) | 40 | ASKIP,NORM | YELLOW | - |
| CURTIME | 70 | (2,71) | 8 | ASKIP,NORM | BLUE | 'hh:mm:ss' |
| PAGENO | 82 | (4,76) | 3 | - | - | - |
| ACCTSID | 89 | (6,44) | 11 | FSET,IC,NORM,UNPROT | GREEN UNDERLINE | - |
| CARDSID | 101 | (7,44) | 16 | FSET,NORM,UNPROT | GREEN UNDERLINE | - |
| CRDSEL1 | 140 | (11,12) | 1 | FSET,NORM,PROT | DEFAULT UNDERLINE | - |
| ACCTNO1 | 147 | (11,22) | 11 | NORM,PROT | DEFAULT OFF | - |
| CRDNUM1 | 152 | (11,43) | 16 | NORM,PROT | DEFAULT OFF | - |
| CRDSTS1 | 157 | (11,67) | 1 | NORM,PROT | DEFAULT OFF | - |
| CRDSEL2 | 162 | (12,12) | 1 | FSET,NORM,PROT | DEFAULT UNDERLINE | - |
| CRDSTP2 | 169 | (12,14) | 1 | ASKIP,DRK,FSET | DEFAULT OFF | - |
| ACCTNO2 | 174 | (12,22) | 11 | NORM,PROT | DEFAULT OFF | - |
| CRDNUM2 | 179 | (12,43) | 16 | NORM,PROT | DEFAULT OFF | - |
| CRDSTS2 | 184 | (12,67) | 1 | NORM,PROT | DEFAULT OFF | - |
| CRDSEL3 | 189 | (13,12) | 1 | FSET,NORM,PROT | DEFAULT UNDERLINE | - |
| CRDSTP3 | 196 | (13,14) | 1 | ASKIP,DRK,FSET | DEFAULT OFF | - |
| ACCTNO3 | 201 | (13,22) | 11 | NORM,PROT | DEFAULT OFF | - |
| CRDNUM3 | 206 | (13,43) | 16 | NORM,PROT | DEFAULT OFF | - |
| CRDSTS3 | 211 | (13,67) | 1 | NORM,PROT | DEFAULT OFF | - |
| CRDSEL4 | 216 | (14,12) | 1 | FSET,NORM,PROT | DEFAULT UNDERLINE | - |
| CRDSTP4 | 223 | (14,14) | 1 | ASKIP,DRK,FSET | DEFAULT OFF | - |
| ACCTNO4 | 228 | (14,22) | 11 | NORM,PROT | DEFAULT OFF | - |
| CRDNUM4 | 233 | (14,43) | 16 | NORM,PROT | DEFAULT OFF | - |
| CRDSTS4 | 238 | (14,67) | 1 | NORM,PROT | DEFAULT OFF | - |
| CRDSEL5 | 243 | (15,12) | 1 | FSET,NORM,PROT | DEFAULT UNDERLINE | - |
| CRDSTP5 | 250 | (15,14) | 1 | ASKIP,DRK,FSET | DEFAULT OFF | - |
| ACCTNO5 | 255 | (15,22) | 11 | NORM,PROT | DEFAULT OFF | - |
| CRDNUM5 | 260 | (15,43) | 16 | NORM,PROT | DEFAULT OFF | - |
| CRDSTS5 | 265 | (15,67) | 1 | NORM,PROT | DEFAULT OFF | - |
| CRDSEL6 | 270 | (16,12) | 1 | FSET,NORM,PROT | DEFAULT UNDERLINE | - |
| CRDSTP6 | 277 | (16,14) | 1 | ASKIP,DRK,FSET | DEFAULT OFF | - |
| ACCTNO6 | 282 | (16,22) | 11 | NORM,PROT | DEFAULT OFF | - |
| CRDNUM6 | 287 | (16,43) | 16 | NORM,PROT | DEFAULT OFF | - |
| CRDSTS6 | 292 | (16,67) | 1 | NORM,PROT | DEFAULT OFF | - |
| CRDSEL7 | 297 | (17,12) | 1 | FSET,NORM,PROT | DEFAULT UNDERLINE | - |
| CRDSTP7 | 304 | (17,14) | 1 | ASKIP,DRK,FSET | DEFAULT OFF | - |
| ACCTNO7 | 309 | (17,22) | 11 | NORM,PROT | DEFAULT OFF | - |
| CRDNUM7 | 314 | (17,43) | 16 | NORM,PROT | DEFAULT OFF | - |
| CRDSTS7 | 319 | (17,67) | 1 | NORM,PROT | DEFAULT OFF | - |
| INFOMSG | 324 | (20,19) | 45 | PROT | NEUTRAL OFF | - |
| ERRMSG | 331 | (23,1) | 78 | ASKIP,BRT,FSET | RED | - |

Screen labels: `Tran:` ((1,1), line 29); `Date:` ((1,65), line 42); `Prog:` ((2,1), line 52); `Time:` ((2,65), line 65); `List Credit Cards` ((4,31), line 75); `Page` ((4,70), line 79); `Account Number    :` ((6,22), line 84); `Credit Card Number:` ((7,22), line 96); `Select` ((9,10), line 108); `Account Number` ((9,21), line 112); `Card Number` ((9,45), line 116); `Active` ((9,66), line 120); `------` ((10,10), line 124); `---------------` ((10,20), line 128); `---------------` ((10,43), line 132); `--------` ((10,65), line 136); `F3=Exit F7=Backward  F8=Forward` ((24,1), line 335)

Program-side attribute, colour and cursor settings on map fields:

| Line | Paragraph | Field | Setting | Value |
|---|---|---|---|---|
| L671 | 1100-SCREEN-INIT | INFOMSG | colour | DFHBMDAR |
| L753 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL1 | attribute | DFHBMPRF |
| L756 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL1 | colour | DFHRED |
| L761 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL1 | attribute | DFHBMFSE |
| L766 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL2 | attribute | DFHBMPRO |
| L769 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL2 | colour | DFHRED |
| L770 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL2 | cursor (length -1) | -1 |
| L772 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL2 | attribute | DFHBMFSE |
| L777 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL3 | attribute | DFHBMPRO |
| L781 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL3 | colour | DFHRED |
| L782 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL3 | cursor (length -1) | -1 |
| L784 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL3 | attribute | DFHBMFSE |
| L789 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL4 | attribute | DFHBMPRO |
| L793 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL4 | colour | DFHRED |
| L794 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL4 | cursor (length -1) | -1 |
| L796 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL4 | attribute | DFHBMFSE |
| L801 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL5 | attribute | DFHBMPRO |
| L804 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL5 | colour | DFHRED |
| L805 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL5 | cursor (length -1) | -1 |
| L807 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL5 | attribute | DFHBMFSE |
| L812 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL6 | attribute | DFHBMPRO |
| L816 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL6 | colour | DFHRED |
| L817 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL6 | cursor (length -1) | -1 |
| L819 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL6 | attribute | DFHBMFSE |
| L824 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL7 | attribute | DFHBMPRO |
| L827 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL7 | colour | DFHRED |
| L828 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL7 | cursor (length -1) | -1 |
| L830 | 1250-SETUP-ARRAY-ATTRIBS | CRDSEL7 | attribute | DFHBMFSE |
| L848 | 1300-SETUP-SCREEN-ATTRS | ACCTSID | attribute | DFHBMFSE |
| L853 | 1300-SETUP-SCREEN-ATTRS | ACCTSID | attribute | DFHBMFSE |
| L860 | 1300-SETUP-SCREEN-ATTRS | CARDSID | attribute | DFHBMFSE |
| L866 | 1300-SETUP-SCREEN-ATTRS | CARDSID | attribute | DFHBMFSE |
| L873 | 1300-SETUP-SCREEN-ATTRS | ACCTSID | colour | DFHRED |
| L874 | 1300-SETUP-SCREEN-ATTRS | ACCTSID | cursor (length -1) | -1 |
| L878 | 1300-SETUP-SCREEN-ATTRS | CARDSID | colour | DFHRED |
| L879 | 1300-SETUP-SCREEN-ATTRS | CARDSID | cursor (length -1) | -1 |
| L885 | 1300-SETUP-SCREEN-ATTRS | ACCTSID | cursor (length -1) | -1 |
| L929 | 1400-SETUP-MESSAGE | INFOMSG | colour | DFHNEUTR |
