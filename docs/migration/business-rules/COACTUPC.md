# COACTUPC business rules

Account update (transaction `CAUP`, mapset `COACTUP` map `CACTUPA`). The user keys an account id; the program
reads the card cross-reference (account alternate path), the account and the customer, shows them, edits every
changed field, asks for F5 confirmation, locks both records with READ UPDATE, checks neither changed, and
REWRITEs account then customer. Edit order and messages below are the source order (prior-work-lessons L28).

## Business rules

### State machine (ACUP-CHANGE-ACTION)

Not fetched -> `S` show details -> `E` changes not OK / `N` changes OK, waiting for F5 -> `C` done, `L` lock
error, `F` update failed (set in 2000-DECIDE-ACTION, L2562-2642).

### Entry, keys and navigation

| Paragraph | Rule | Source |
|---|---|---|
| 0000-MAIN | `HANDLE ABEND LABEL(ABEND-ROUTINE)`. | L862-863 |
| 0000-MAIN | No commarea, or from the menu and not re-entering: commareas reset, details not fetched. | L880-892 |
| 0000-MAIN | Valid keys ENTER, PF3, PF5 only in state `N`, PF12 only once details were fetched; anything else is treated as ENTER. | L905-916 |
| 0000-MAIN | PF3: XCTL to FROM-PROGRAM / FROM-TRANID (menu when blank) after `EXEC CICS SYNCPOINT`. | L927-963 |
| 0000-MAIN | First entry: blank screen, state not fetched. State `C` or `F`: commarea and CDEMO-ACCT-ID cleared, fresh screen. | L964-989 |
| 0000-MAIN | Otherwise 1000-PROCESS-INPUTS, 2000-DECIDE-ACTION, 3000-SEND-MAP. | L996-1003 |
| COMMON-RETURN | `RETURN TRANSID` with CARDDEMO-COMMAREA + this program's commarea (old and new values). | L1007-1020 |

### Receive (1100-RECEIVE-MAP)

| Paragraph | Rule | Source |
|---|---|---|
| 1100-RECEIVE-MAP | RECEIVE MAP into CACTUPAI; a field equal to `*` or spaces becomes low-values (no value). Only the account id is taken while details are not fetched. | L1039-1061 |
| 1100-RECEIVE-MAP | Money fields: when `TEST-NUMVAL-C` = 0 the value is converted with `NUMVAL-C` into a `S9(10)V99` REDEFINES (credit limit, cash limit, balance, cycle credit, cycle debit); otherwise the text is kept for the edit to reject. | L1078-1136, L762-770 |

- **Assumption:** `NUMVAL-C` into `S9(10)V99` with no ROUNDED truncates digits beyond 2 decimals and above 10 integer digits; the Java port should use scale 2 with `RoundingMode.DOWN` and reject values that overflow 10 integer digits only if the edit rejects them (it does not).

### Edits (1200-EDIT-MAP-INPUTS)

| Paragraph | Rule | Message | Source |
|---|---|---|---|
| 1200-EDIT-MAP-INPUTS | Not fetched: only the account is edited; blank account = | `No input received` | L1433-1442 |
| 1210-EDIT-ACCOUNT | Blank / low-values: prompt. | `Account number not provided` | L1787-1795 |
| 1210-EDIT-ACCOUNT | Not numeric or zero. | `Account Number if supplied must be a 11 digit` | L1802-1812 |
| 1200-EDIT-MAP-INPUTS | Fetched: 1205-COMPARE-OLD-NEW. No change, or state `N` / `C`, skips all field edits. | `No change detected with respect to values fetched.` | L1460-1466 |
| 1205-COMPARE-OLD-NEW | Account fields compared exactly, status upper-cased, group id trimmed + upper-cased; customer text fields trimmed + upper-cased, phones, SSN, DOB, EFT id and FICO exact. A case-only change is "no change". | - | L1681-1775 |
| 1200-EDIT-MAP-INPUTS | Otherwise state `E` and the edits run in this order; all pass = state `N`. | - | L1470-1674 |

Field edits, in source order. The message is the field label (L1472-1657) followed by the edit's suffix. Only
the first error's message is shown (`IF WS-RETURN-MSG-OFF`), but every edit runs and colours its field.

| # | Field (label) | Edit paragraph | Source |
|---|---|---|---|
| 1 | `Account Status` | 1220-EDIT-YESNO | L1472-1476 |
| 2 | `Open Date` | EDIT-DATE-CCYYMMDD (`app/cpy/CSUTLDPY.cpy:18`) | L1478-1482 |
| 3 | `Credit Limit` | 1250-EDIT-SIGNED-9V2 | L1484-1488 |
| 4 | `Expiry Date` | EDIT-DATE-CCYYMMDD | L1490-1494 |
| 5 | `Cash Credit Limit` | 1250-EDIT-SIGNED-9V2 | L1496-1501 |
| 6 | `Reissue Date` | EDIT-DATE-CCYYMMDD | L1503-1507 |
| 7 | `Current Balance` | 1250-EDIT-SIGNED-9V2 | L1509-1513 |
| 8 | `Current Cycle Credit Limit` | 1250-EDIT-SIGNED-9V2 | L1515-1520 |
| 9 | `Current Cycle Debit Limit` | 1250-EDIT-SIGNED-9V2 | L1522-1527 |
| 10 | `SSN` | 1265-EDIT-US-SSN | L1529-1530 |
| 11 | `Date of Birth` | EDIT-DATE-CCYYMMDD then EDIT-DATE-OF-BIRTH (`app/cpy/CSUTLDPY.cpy:341-368`): must be strictly before today (INTEGER-OF-DATE of today `>` date), so today and future dates fail with `Date of Birth:cannot be in the future ` and day, month and year flagged | L1533-1542 |
| 12 | `FICO Score` | 1245-EDIT-NUM-REQD length 3, then 1275-EDIT-FICO-SCORE | L1545-1554 |
| 13 | `First Name` | 1225-EDIT-ALPHA-REQD length 25 | L1560-1565 |
| 14 | `Middle Name` | 1235-EDIT-ALPHA-OPT length 25 | L1568-1573 |
| 15 | `Last Name` | 1225-EDIT-ALPHA-REQD length 25 | L1576-1581 |
| 16 | `Address Line 1` | 1215-EDIT-MANDATORY length 50 | L1584-1589 |
| 17 | `State` | 1225-EDIT-ALPHA-REQD length 2, then 1270-EDIT-US-STATE-CD | L1592-1600 |
| 18 | `Zip` | 1245-EDIT-NUM-REQD length 5 | L1605-1610 |
| 19 | `City` (address line 3; the line-2 edit is commented out, so line 2 is never edited) | 1225-EDIT-ALPHA-REQD length 50 | L1614-1620 |
| 20 | `Country` | 1225-EDIT-ALPHA-REQD length 3 | L1623-1629 |
| 21 | `Phone Number 1` | 1260-EDIT-US-PHONE-NUM | L1632-1637 |
| 22 | `Phone Number 2` | 1260-EDIT-US-PHONE-NUM | L1640-1645 |
| 23 | `EFT Account Id` | 1245-EDIT-NUM-REQD length 10 | L1648-1654 |
| 24 | `Primary Card Holder` | 1220-EDIT-YESNO | L1657-1662 |
| 25 | state + zip | 1280-EDIT-US-STATE-ZIP-CD, only if both passed | L1665-1667 |

Edit paragraphs:

| Paragraph | Rule | Message suffix | Source |
|---|---|---|---|
| 1215-EDIT-MANDATORY | Low-values, spaces or trimmed length 0. | ` must be supplied.` | L1824-1851 |
| 1220-EDIT-YESNO | Blank / zeros: | ` must be supplied.` | L1856-1872 |
| 1220-EDIT-YESNO | Not `Y` / `N` (FLG-YES-NO-ISVALID, upper case only; prior-work-lessons L29). | ` must be Y or N.` | L1878-1889 |
| 1225-EDIT-ALPHA-REQD | Blank: ` must be supplied.`; A-Z and a-z converted to spaces, anything left (digits, apostrophe, hyphen, period): | ` can have alphabets only.` | L1898-1950 |
| 1235-EDIT-ALPHA-OPT | Blank is valid; otherwise as above. | ` can have alphabets only.` | L2012-2056 |
| 1245-EDIT-NUM-REQD | Blank: ` must be supplied.`; not NUMERIC: ` must be all numeric.`; NUMVAL = 0: | ` must not be zero.` | L2109-2175 |
| 1230-EDIT-ALPHANUM-REQD, 1240-EDIT-ALPHANUM-OPT | Same pattern with A-Z, a-z, 0-9 allowed; ` can have numbers or alphabets only.` Not performed by 1200-EDIT-MAP-INPUTS. | ` can have numbers or alphabets only.` | L1955-2008, L2061-2104 |
| 1250-EDIT-SIGNED-9V2 | Blank: ` must be supplied.`; `TEST-NUMVAL-C` not 0 (accepts sign, `$`, commas, decimal point; negative values are accepted): | ` is not valid` | L2180-2219 |
| 1260-EDIT-US-PHONE-NUM | All three parts blank = valid (phone optional). **Source quirk:** the blank test checks the area code twice and the line number only for low-values (L2238); prior-work-lessons L30 keeps it. | - | L2225-2245 |
| EDIT-AREA-CODE | Required, numeric, non-zero, and in the NANP general-purpose list (`app/cpy/CSLKPCDY.cpy:521`). | `: Area code must be supplied.` / `: Area code must be A 3 digit number.` / `: Area code cannot be zero` / `: Not valid North America general purpose area code` | L2246-2315 |
| EDIT-US-PHONE-PREFIX | Required, numeric, non-zero. | `: Prefix code must be supplied.` / `: Prefix code must be A 3 digit number.` / `: Prefix code cannot be zero` | L2316-2368 |
| EDIT-US-PHONE-LINENUM | Required, numeric, non-zero. | `: Line number code must be supplied.` / `: Line number code must be A 4 digit number.` / `: Line number code cannot be zero` | L2370-2422 |
| 1265-EDIT-US-SSN | Part 1 (`SSN: First 3 chars`) numeric, non-zero, not 000, 666 or 900-999 (INVALID-SSN-PART1, L121); part 2 (`SSN 4th & 5th chars`) 2 digits; part 3 (`SSN Last 4 chars`) 4 digits, each via 1245. | `: should not be 000, 666, or between 900 and 999` | L2431-2488 |
| 1270-EDIT-US-STATE-CD | Must be in VALID-US-STATE-CODE (`app/cpy/CSLKPCDY.cpy:1013`). | `: is not a valid state code` | L2493-2510 |
| 1275-EDIT-FICO-SCORE | 300-850 (FICO-RANGE-IS-VALID, L848). | `: should be between 300 and 850` | L2514-2530 |
| 1280-EDIT-US-STATE-ZIP-CD | State + first two zip digits must be in VALID-US-STATE-ZIP-CD2-COMBO (`app/cpy/CSLKPCDY.cpy:1073`). | `Invalid zip code for state` | L2536-2557 |

- No cross-field rules exist (no expiry >= open, cash <= credit, non-negative limits); do not add them (prior-work-lessons L29).

### Decide action

| Paragraph | Rule | Source |
|---|---|---|
| 2000-DECIDE-ACTION | Not fetched or PF12 with a valid account: 9000-READ-ACCT; customer found = `S`. | L2568-2584 |
| 2000-DECIDE-ACTION | `S` with valid changes = `N`; error or no change stays. | L2585-2595 |
| 2000-DECIDE-ACTION | `N` + PF5: 9600-WRITE-PROCESSING; account lock error `L`, update failed `F`, changed by someone else ACUP-SHOW-DETAILS, else `C`. **Source defect:** a customer lock failure (COULD-NOT-LOCK-CUST-FOR-UPDATE, L3939) is not tested here, so it falls to OTHER and shows `C` (changes done) although nothing was written. | L2602-2619 |
| 2000-DECIDE-ACTION | `C`: back to `S`; with no FROM-TRANID the account, card and status in the commarea are cleared. | L2625-2632 |
| 2000-DECIDE-ACTION | Any other state: ABEND-CODE `0001`, message `UNEXPECTED DATA SCENARIO`, ABEND-ROUTINE. | L2633-2639 |

### File access

| Paragraph | Rule | Message | Source |
|---|---|---|---|
| 9000-READ-ACCT | Read xref, then account, then customer; stop at the first not found. | - | L3608-3644 |
| 9200-GETCARDXREF-BYACCT | `EXEC CICS READ DATASET(LIT-CARDXREFNAME-ACCT-PATH)` (alternate path by account id, L581). Gives customer id and card number. NOTFND: `Account:` + id + ` not found in` + ` Cross ref file.  Resp:` + RESP + ` Reas:` + RESP2. | ` Cross ref file.  Resp:` | L3650-3697 |
| 9300-GETACCTDATA-BYACCT | `READ DATASET(ACCTDAT)` by account id. NOTFND: `Account:` id ` not found in` ` Acct Master file.Resp:` ... | ` Acct Master file.Resp:` | L3701-3747 |
| 9400-GETCUSTDATA-BYCUST | `READ DATASET(CUSTDAT)` by customer id from the xref. NOTFND: `CustId:` id ` not found` ` in customer master.Resp: ` ... ` REAS:` ... | ` in customer master.Resp: ` | L3752-3796 |
| 9500-STORE-FETCHED-DATA | Account, customer, names, status and card number into CARDDEMO-COMMAREA; every field into ACUP-OLD-DETAILS (DOB stored as `YYYYMMDD`, L746). | - | L3801-3884 |
| 9600-WRITE-PROCESSING | `READ FILE(ACCTDAT) UPDATE` by the account id on the screen; not NORMAL: | `Could not lock account record for update` | L3888-3912 |
| 9600-WRITE-PROCESSING | `READ FILE(CUSTDAT) UPDATE` by CDEMO-CUST-ID; not NORMAL: | `Could not lock customer record for update` | L3919-3939 |
| 9700-CHECK-CHANGE-IN-REC | Both records compared with the fetched values (group id lower-cased, customer text upper-cased, DOB `YYYY-MM-DD` slices vs the `YYYYMMDD` copy). Any difference: values refreshed, no rewrite; locks held until the task ends. | `Record changed by some one else. Please review` | L4109-4192, L3947-3950 |
| 9600-WRITE-PROCESSING | ACCT-UPDATE-RECORD built from the new values; dates `YYYY-MM-DD` by STRING. `REWRITE FILE(ACCTDAT)`; not NORMAL: message, exit (nothing written). | `Update of record failed` | L3956-4083 |
| 9600-WRITE-PROCESSING | CUST-UPDATE-RECORD: phones rebuilt as `(AAA)BBB-CCCC`, DOB `YYYY-MM-DD`. `REWRITE FILE(CUSTDAT)`; not NORMAL: message and `EXEC CICS SYNCPOINT ROLLBACK`. ACCTDAT and CUSTDAT are defined `RECOVERY(NONE)` (`app/csd/CARDDEMO.CSD:1-9`, `app/csd/CARDDEMO.CSD:50-59`), so the rollback does not undo the account REWRITE: the account change stays. | `Update of record failed` | L4007-4103 |

- **Source defect (prior-work-lessons L31):** ACCT-UPDATE-RECORD (L418-433) has no ACCT-ADDR-ZIP, unlike `app/cpy/CVACT01Y.cpy:15-16`, so the new group id is written into the zip bytes and the real group-id bytes become spaces. Reported, not reproduced.
- Two-record unit of work: both rewrites commit together at task end (prior-work-lessons L17).

### Screen

| Paragraph | Rule | Source |
|---|---|---|
| 3100-SCREEN-INIT | Map cleared; titles, transaction and program name, current date and time `HH:MM:SS`. | L2668-2692 |
| 3200-SETUP-SCREEN-VARS | Account id echoed (zero shows blank). Not fetched or account 0: 3201-SHOW-INITIAL-VALUES; `S`: 3202; changes made: 3203; other: 3202. | L2698-2726 |
| 3201-SHOW-INITIAL-VALUES | All detail fields low-values. | L2731-2781 |
| 3202-SHOW-ORIGINAL-VALUES | Fetched values; money edited through WS-EDIT-CURRENCY-9-2-F `PIC +ZZZ,ZZZ,ZZZ.99` (L371). | L2787-2865 |
| 3203-SHOW-UPDATED-VALUES | New values; a money field that passed its edit is shown formatted, otherwise the text as typed. | L2870-2949 |
| 3390-SETUP-INFOMSG-ATTRS | Info line dark when empty; F12 hint bright once changes are made (not after `C`); F5 and F12 bright while confirmation is pending. | L3566-3583 |
| 3250-SETUP-INFOMSG | Info line: `Enter or update id of account to update` (no details), `Update account details presented above.` (`S`/`E`), `Changes validated.Press F5 to save` (`N`), `Changes committed to database` (`C`), `Changes unsuccessful. Please try again` (`L`/`F`). Error line = WS-RETURN-MSG. | L2955-2982, L466-477 |
| 3300-SETUP-SCREEN-ATTRS | Not fetched: only the account id is enterable. `S`/`E`: account protected, detail fields unprotected (3320-UNPROTECT-FEW-ATTRS, including balance and cycle fields). `N`/`C`: all protected (3310-PROTECT-ALL-ATTRS). Fields in error red, blank required fields show `*`. | L2986-3561 |
| 1000-PROCESS-INPUTS | Receive the map (1100-RECEIVE-MAP), then edit it (1200-EDIT-MAP-INPUTS). | L1025-1034 |
| 3000-SEND-MAP | Screen init, variables, info message, attributes, info-message attributes, then send. | L2649-2662 |
| 3310-PROTECT-ALL-ATTRS | Sets every input field to protected (`DFHBMPRF`). | L3441-3495 |
| 3320-UNPROTECT-FEW-ATTRS | Sets the editable detail fields to unprotected (`DFHBMFSE`), e.g. account status; some fields such as ACSTNUM and ACSCTRY stay protected. | L3500-3561 |
| 3400-SEND-SCREEN | SEND MAP CURSOR ERASE FREEKB. | L3589-3602 |

### Abend

| Paragraph | Rule | Source |
|---|---|---|
| ABEND-ROUTINE | Default message `UNEXPECTED ABEND OCCURRED.`, culprit `COACTUPC`, SEND ABEND-DATA (CSMSG02Y, `app/cpy/CSMSG02Y.cpy:21-29`) NOHANDLE ERASE, HANDLE ABEND CANCEL, `ABEND ABCODE('9999')`. | L4203-4225 |

Shared procedure copybooks: [CSSTRPFY](CSSTRPFY.md) (COPY L4199; YYYY-STORE-PFKEY) and [CSUTLDPY](CSUTLDPY.md) (COPY L4232; date edits).

<!-- BEGIN GENERATED SOURCE FACTS: do not edit below this line -->

## Source facts

Generated by `scripts/business_rules/source_facts.py` from `app/cbl/COACTUPC.cbl` (4236 lines, online (CICS)). `Lnnn` is a line of `app/cbl/COACTUPC.cbl`; other citations name their file. Do not edit by hand.

Copybooks: CSUTLDWY (L166), CVCRD01Y (L597), CSLKPCDY (L602), DFHBMSCA (L615), DFHAID (L616), COTTL01Y (L620), COACTUP (L623), CSDAT01Y (L626), CSMSG01Y (L629), CSMSG02Y (L632), CSUSR01Y (L635), CVACT01Y (L640), CVACT03Y (L643), CVCUS01Y (L646), COCOM01Y (L650), CSSETATY (L3208), CSSETATY (L3214), CSSETATY (L3220), CSSETATY (L3226), CSSETATY (L3232), CSSETATY (L3238), CSSETATY (L3244), CSSETATY (L3250), CSSETATY (L3256), CSSETATY (L3262), CSSETATY (L3268), CSSETATY (L3274), CSSETATY (L3280), CSSETATY (L3286), CSSETATY (L3292), CSSETATY (L3298), CSSETATY (L3304), CSSETATY (L3310), CSSETATY (L3316), CSSETATY (L3322), CSSETATY (L3328), CSSETATY (L3334), CSSETATY (L3340), CSSETATY (L3346), CSSETATY (L3352), CSSETATY (L3358), CSSETATY (L3364), CSSETATY (L3370), CSSETATY (L3376), CSSETATY (L3382), CSSETATY (L3388), CSSETATY (L3394), CSSETATY (L3400), CSSETATY (L3405), CSSETATY (L3411), CSSETATY (L3417), CSSETATY (L3422), CSSETATY (L3427), CSSETATY (L3432), CSSTRPFY (L4199), CSUTLDPY (L4232)

#### Paragraphs

| Paragraph | Lines | Performs / GO TO | Performed by |
|---|---|---|---|
| 0000-MAIN | L859-1005 | 3000-SEND-MAP THRU 3000-SEND-MAP-EXIT, COMMON-RETURN (GO TO), 1000-PROCESS-INPUTS THRU 1000-PROCESS-INPUTS-EXIT, 2000-DECIDE-ACTION THRU 2000-DECIDE-ACTION-EXIT | - |
| COMMON-RETURN | L1007-1020 | - | 0000-MAIN |
| 0000-MAIN-EXIT | L1021-1023 | - | - |
| 1000-PROCESS-INPUTS | L1025-1034 | 1100-RECEIVE-MAP THRU 1100-RECEIVE-MAP-EXIT, 1200-EDIT-MAP-INPUTS THRU 1200-EDIT-MAP-INPUTS-EXIT | 0000-MAIN |
| 1000-PROCESS-INPUTS-EXIT | L1036-1038 | - | - |
| 1100-RECEIVE-MAP | L1039-1425 | 1100-RECEIVE-MAP-EXIT (GO TO) | 1000-PROCESS-INPUTS |
| 1100-RECEIVE-MAP-EXIT | L1426-1428 | - | 1100-RECEIVE-MAP |
| 1200-EDIT-MAP-INPUTS | L1429-1676 | 1210-EDIT-ACCOUNT THRU 1210-EDIT-ACCOUNT-EXIT, 1200-EDIT-MAP-INPUTS-EXIT (GO TO), 1205-COMPARE-OLD-NEW THRU 1205-COMPARE-OLD-NEW-EXIT, 1220-EDIT-YESNO THRU 1220-EDIT-YESNO-EXIT, 1250-EDIT-SIGNED-9V2 THRU 1250-EDIT-SIGNED-9V2-EXIT, 1265-EDIT-US-SSN THRU 1265-EDIT-US-SSN-EXIT, 1245-EDIT-NUM-REQD THRU 1245-EDIT-NUM-REQD-EXIT, 1275-EDIT-FICO-SCORE THRU 1275-EDIT-FICO-SCORE-EXIT, 1225-EDIT-ALPHA-REQD THRU 1225-EDIT-ALPHA-REQD-EXIT, 1235-EDIT-ALPHA-OPT THRU 1235-EDIT-ALPHA-OPT-EXIT, 1215-EDIT-MANDATORY THRU 1215-EDIT-MANDATORY-EXIT, 1270-EDIT-US-STATE-CD THRU 1270-EDIT-US-STATE-CD-EXIT, 1260-EDIT-US-PHONE-NUM THRU 1260-EDIT-US-PHONE-NUM-EXIT, 1280-EDIT-US-STATE-ZIP-CD THRU 1280-EDIT-US-STATE-ZIP-CD-EXIT | 1000-PROCESS-INPUTS |
| 1200-EDIT-MAP-INPUTS-EXIT | L1678-1680 | - | 1200-EDIT-MAP-INPUTS |
| 1205-COMPARE-OLD-NEW | L1681-1775 | 1205-COMPARE-OLD-NEW-EXIT (GO TO) | 1200-EDIT-MAP-INPUTS |
| 1205-COMPARE-OLD-NEW-EXIT | L1777-1779 | - | 1205-COMPARE-OLD-NEW |
| 1210-EDIT-ACCOUNT | L1783-1818 | 1210-EDIT-ACCOUNT-EXIT (GO TO) | 1200-EDIT-MAP-INPUTS |
| 1210-EDIT-ACCOUNT-EXIT | L1820-1822 | - | 1210-EDIT-ACCOUNT |
| 1215-EDIT-MANDATORY | L1824-1851 | 1215-EDIT-MANDATORY-EXIT (GO TO) | 1200-EDIT-MAP-INPUTS |
| 1215-EDIT-MANDATORY-EXIT | L1852-1854 | - | 1215-EDIT-MANDATORY |
| 1220-EDIT-YESNO | L1856-1893 | 1220-EDIT-YESNO-EXIT (GO TO) | 1200-EDIT-MAP-INPUTS |
| 1220-EDIT-YESNO-EXIT | L1894-1896 | - | 1220-EDIT-YESNO |
| 1225-EDIT-ALPHA-REQD | L1898-1950 | 1225-EDIT-ALPHA-REQD-EXIT (GO TO) | 1200-EDIT-MAP-INPUTS |
| 1225-EDIT-ALPHA-REQD-EXIT | L1951-1953 | - | 1225-EDIT-ALPHA-REQD |
| 1230-EDIT-ALPHANUM-REQD | L1955-2008 | 1230-EDIT-ALPHANUM-REQD-EXIT (GO TO) | - |
| 1230-EDIT-ALPHANUM-REQD-EXIT | L2009-2011 | - | 1230-EDIT-ALPHANUM-REQD |
| 1235-EDIT-ALPHA-OPT | L2012-2056 | 1235-EDIT-ALPHA-OPT-EXIT (GO TO) | 1200-EDIT-MAP-INPUTS |
| 1235-EDIT-ALPHA-OPT-EXIT | L2057-2059 | - | 1235-EDIT-ALPHA-OPT |
| 1240-EDIT-ALPHANUM-OPT | L2061-2104 | 1240-EDIT-ALPHANUM-OPT-EXIT (GO TO) | - |
| 1240-EDIT-ALPHANUM-OPT-EXIT | L2105-2107 | - | 1240-EDIT-ALPHANUM-OPT |
| 1245-EDIT-NUM-REQD | L2109-2175 | 1245-EDIT-NUM-REQD-EXIT (GO TO) | 1200-EDIT-MAP-INPUTS, 1265-EDIT-US-SSN |
| 1245-EDIT-NUM-REQD-EXIT | L2176-2178 | - | 1245-EDIT-NUM-REQD |
| 1250-EDIT-SIGNED-9V2 | L2180-2219 | 1250-EDIT-SIGNED-9V2-EXIT (GO TO) | 1200-EDIT-MAP-INPUTS |
| 1250-EDIT-SIGNED-9V2-EXIT | L2221-2223 | - | 1250-EDIT-SIGNED-9V2 |
| 1260-EDIT-US-PHONE-NUM | L2225-2245 | EDIT-US-PHONE-EXIT (GO TO) | 1200-EDIT-MAP-INPUTS |
| EDIT-AREA-CODE | L2246-2315 | EDIT-US-PHONE-PREFIX (GO TO) | - |
| EDIT-US-PHONE-PREFIX | L2316-2368 | EDIT-US-PHONE-LINENUM (GO TO) | EDIT-AREA-CODE |
| EDIT-US-PHONE-LINENUM | L2370-2422 | EDIT-US-PHONE-EXIT (GO TO) | EDIT-US-PHONE-PREFIX |
| EDIT-US-PHONE-EXIT | L2424-2426 | - | 1260-EDIT-US-PHONE-NUM, EDIT-US-PHONE-LINENUM |
| 1260-EDIT-US-PHONE-NUM-EXIT | L2427-2429 | - | - |
| 1265-EDIT-US-SSN | L2431-2488 | 1245-EDIT-NUM-REQD THRU 1245-EDIT-NUM-REQD-EXIT | 1200-EDIT-MAP-INPUTS |
| 1265-EDIT-US-SSN-EXIT | L2489-2491 | - | - |
| 1270-EDIT-US-STATE-CD | L2493-2510 | 1270-EDIT-US-STATE-CD-EXIT (GO TO) | 1200-EDIT-MAP-INPUTS |
| 1270-EDIT-US-STATE-CD-EXIT | L2511-2513 | - | 1270-EDIT-US-STATE-CD |
| 1275-EDIT-FICO-SCORE | L2514-2530 | 1275-EDIT-FICO-SCORE-EXIT (GO TO) | 1200-EDIT-MAP-INPUTS |
| 1275-EDIT-FICO-SCORE-EXIT | L2531-2533 | - | 1275-EDIT-FICO-SCORE |
| 1280-EDIT-US-STATE-ZIP-CD | L2536-2557 | 1280-EDIT-US-STATE-ZIP-CD-EXIT (GO TO) | 1200-EDIT-MAP-INPUTS |
| 1280-EDIT-US-STATE-ZIP-CD-EXIT | L2558-2560 | - | 1280-EDIT-US-STATE-ZIP-CD |
| 2000-DECIDE-ACTION | L2562-2642 | 9000-READ-ACCT THRU 9000-READ-ACCT-EXIT, 9600-WRITE-PROCESSING THRU 9600-WRITE-PROCESSING-EXIT, ABEND-ROUTINE THRU ABEND-ROUTINE-EXIT | 0000-MAIN |
| 2000-DECIDE-ACTION-EXIT | L2643-2645 | - | - |
| 3000-SEND-MAP | L2649-2662 | 3100-SCREEN-INIT THRU 3100-SCREEN-INIT-EXIT, 3200-SETUP-SCREEN-VARS THRU 3200-SETUP-SCREEN-VARS-EXIT, 3250-SETUP-INFOMSG THRU 3250-SETUP-INFOMSG-EXIT, 3300-SETUP-SCREEN-ATTRS THRU 3300-SETUP-SCREEN-ATTRS-EXIT, 3390-SETUP-INFOMSG-ATTRS THRU 3390-SETUP-INFOMSG-ATTRS-EXIT, 3400-SEND-SCREEN THRU 3400-SEND-SCREEN-EXIT | 0000-MAIN |
| 3000-SEND-MAP-EXIT | L2664-2666 | - | - |
| 3100-SCREEN-INIT | L2668-2692 | - | 3000-SEND-MAP |
| 3100-SCREEN-INIT-EXIT | L2694-2696 | - | - |
| 3200-SETUP-SCREEN-VARS | L2698-2726 | 3201-SHOW-INITIAL-VALUES THRU 3201-SHOW-INITIAL-VALUES-EXIT, 3202-SHOW-ORIGINAL-VALUES THRU 3202-SHOW-ORIGINAL-VALUES-EXIT, 3203-SHOW-UPDATED-VALUES THRU 3203-SHOW-UPDATED-VALUES-EXIT | 3000-SEND-MAP |
| 3200-SETUP-SCREEN-VARS-EXIT | L2727-2729 | - | - |
| 3201-SHOW-INITIAL-VALUES | L2731-2781 | - | 3200-SETUP-SCREEN-VARS |
| 3201-SHOW-INITIAL-VALUES-EXIT | L2783-2785 | - | - |
| 3202-SHOW-ORIGINAL-VALUES | L2787-2865 | - | 3200-SETUP-SCREEN-VARS |
| 3202-SHOW-ORIGINAL-VALUES-EXIT | L2867-2869 | - | - |
| 3203-SHOW-UPDATED-VALUES | L2870-2949 | - | 3200-SETUP-SCREEN-VARS |
| 3203-SHOW-UPDATED-VALUES-EXIT | L2951-2953 | - | - |
| 3250-SETUP-INFOMSG | L2955-2982 | - | 3000-SEND-MAP |
| 3250-SETUP-INFOMSG-EXIT | L2983-2985 | - | - |
| 3300-SETUP-SCREEN-ATTRS | L2986-3436 | 3310-PROTECT-ALL-ATTRS THRU 3310-PROTECT-ALL-ATTRS-EXIT, 3320-UNPROTECT-FEW-ATTRS THRU 3320-UNPROTECT-FEW-ATTRS-EXIT, 3300-SETUP-SCREEN-ATTRS-EXIT (GO TO) | 3000-SEND-MAP |
| 3300-SETUP-SCREEN-ATTRS-EXIT | L3437-3439 | - | 3300-SETUP-SCREEN-ATTRS |
| 3310-PROTECT-ALL-ATTRS | L3441-3495 | - | 3300-SETUP-SCREEN-ATTRS |
| 3310-PROTECT-ALL-ATTRS-EXIT | L3496-3498 | - | - |
| 3320-UNPROTECT-FEW-ATTRS | L3500-3561 | - | 3300-SETUP-SCREEN-ATTRS |
| 3320-UNPROTECT-FEW-ATTRS-EXIT | L3562-3564 | - | - |
| 3390-SETUP-INFOMSG-ATTRS | L3566-3583 | - | 3000-SEND-MAP |
| 3390-SETUP-INFOMSG-ATTRS-EXIT | L3584-3586 | - | - |
| 3400-SEND-SCREEN | L3589-3602 | - | 3000-SEND-MAP |
| 3400-SEND-SCREEN-EXIT | L3603-3605 | - | - |
| 9000-READ-ACCT | L3608-3644 | 9200-GETCARDXREF-BYACCT THRU 9200-GETCARDXREF-BYACCT-EXIT, 9000-READ-ACCT-EXIT (GO TO), 9300-GETACCTDATA-BYACCT THRU 9300-GETACCTDATA-BYACCT-EXIT, 9400-GETCUSTDATA-BYCUST THRU 9400-GETCUSTDATA-BYCUST-EXIT, 9500-STORE-FETCHED-DATA THRU 9500-STORE-FETCHED-DATA-EXIT | 2000-DECIDE-ACTION |
| 9000-READ-ACCT-EXIT | L3647-3649 | - | 9000-READ-ACCT |
| 9200-GETCARDXREF-BYACCT | L3650-3697 | - | 9000-READ-ACCT |
| 9200-GETCARDXREF-BYACCT-EXIT | L3698-3700 | - | - |
| 9300-GETACCTDATA-BYACCT | L3701-3747 | - | 9000-READ-ACCT |
| 9300-GETACCTDATA-BYACCT-EXIT | L3748-3750 | - | - |
| 9400-GETCUSTDATA-BYCUST | L3752-3796 | - | 9000-READ-ACCT |
| 9400-GETCUSTDATA-BYCUST-EXIT | L3797-3799 | - | - |
| 9500-STORE-FETCHED-DATA | L3801-3884 | - | 9000-READ-ACCT |
| 9500-STORE-FETCHED-DATA-EXIT | L3885-3887 | - | - |
| 9600-WRITE-PROCESSING | L3888-4104 | 9600-WRITE-PROCESSING-EXIT (GO TO), 9700-CHECK-CHANGE-IN-REC THRU 9700-CHECK-CHANGE-IN-REC-EXIT | 2000-DECIDE-ACTION |
| 9600-WRITE-PROCESSING-EXIT | L4105-4107 | - | 9600-WRITE-PROCESSING, 9700-CHECK-CHANGE-IN-REC |
| 9700-CHECK-CHANGE-IN-REC | L4109-4192 | 9600-WRITE-PROCESSING-EXIT (GO TO) | 9600-WRITE-PROCESSING |
| 9700-CHECK-CHANGE-IN-REC-EXIT | L4193-4200 | - | - |
| ABEND-ROUTINE | L4203-4225 | - | 2000-DECIDE-ACTION |
| ABEND-ROUTINE-EXIT | L4226-4233 | - | - |

#### Messages

| Condition (SET ... TO TRUE) | Field | Text | Defined | Set in |
|---|---|---|---|---|
| WS-NO-INFO-MESSAGE | WS-INFO-MSG | `SPACES LOW-VALUES` | app/cbl/COACTUPC.cbl:464 | 9000-READ-ACCT L3612 |
| FOUND-ACCOUNT-DATA | WS-INFO-MSG | `Details of selected account shown above` | app/cbl/COACTUPC.cbl:466 | 1200-EDIT-MAP-INPUTS L1452 |
| PROMPT-FOR-SEARCH-KEYS | WS-INFO-MSG | `Enter or update id of account to update` | app/cbl/COACTUPC.cbl:468 | 3250-SETUP-INFOMSG L2959, 3250-SETUP-INFOMSG L2961, 3250-SETUP-INFOMSG L2976 |
| PROMPT-FOR-CHANGES | WS-INFO-MSG | `Update account details presented above.` | app/cbl/COACTUPC.cbl:470 | 3202-SHOW-ORIGINAL-VALUES L2791, 3250-SETUP-INFOMSG L2963, 3250-SETUP-INFOMSG L2965 |
| PROMPT-FOR-CONFIRMATION | WS-INFO-MSG | `Changes validated.Press F5 to save` | app/cbl/COACTUPC.cbl:472 | 3250-SETUP-INFOMSG L2967 |
| CONFIRM-UPDATE-SUCCESS | WS-INFO-MSG | `Changes committed to database` | app/cbl/COACTUPC.cbl:474 | 3250-SETUP-INFOMSG L2969 |
| INFORM-FAILURE | WS-INFO-MSG | `Changes unsuccessful. Please try again` | app/cbl/COACTUPC.cbl:476 | 3250-SETUP-INFOMSG L2972, 3250-SETUP-INFOMSG L2974 |
| WS-EXIT-MESSAGE | WS-RETURN-MSG | `PF03 pressed.Exiting` | app/cbl/COACTUPC.cbl:481 | not set |
| WS-PROMPT-FOR-ACCT | WS-RETURN-MSG | `Account number not provided` | app/cbl/COACTUPC.cbl:483 | 1210-EDIT-ACCOUNT L1792 |
| WS-PROMPT-FOR-LASTNAME | WS-RETURN-MSG | `Last name not provided` | app/cbl/COACTUPC.cbl:485 | not set |
| WS-NAME-MUST-BE-ALPHA | WS-RETURN-MSG | `Name can only contain alphabets and spaces` | app/cbl/COACTUPC.cbl:487 | not set |
| NO-SEARCH-CRITERIA-RECEIVED | WS-RETURN-MSG | `No input received` | app/cbl/COACTUPC.cbl:489 | 1200-EDIT-MAP-INPUTS L1442 |
| NO-CHANGES-DETECTED | WS-RETURN-MSG | `No change detected with respect to values fetched.` | app/cbl/COACTUPC.cbl:491 | 1205-COMPARE-OLD-NEW L1769 |
| SEARCHED-ACCT-ZEROES | WS-RETURN-MSG | `Account number must be a non zero 11 digit number` | app/cbl/COACTUPC.cbl:493 | not set |
| SEARCHED-ACCT-NOT-NUMERIC | WS-RETURN-MSG | `Account number must be a non zero 11 digit number` | app/cbl/COACTUPC.cbl:495 | not set |
| DID-NOT-FIND-ACCT-IN-CARDXREF | WS-RETURN-MSG | `Did not find this account in account card xref file` | app/cbl/COACTUPC.cbl:497 | not set |
| DID-NOT-FIND-ACCT-IN-CARDXREF | WS-RETURN-MSG | `Did not find this account in cards database` | app/cbl/COACTUPC.cbl:513 | not set |
| DID-NOT-FIND-ACCT-IN-ACCTDAT | WS-RETURN-MSG | `Did not find this account in account master file` | app/cbl/COACTUPC.cbl:499 | not set |
| DID-NOT-FIND-CUST-IN-CUSTDAT | WS-RETURN-MSG | `Did not find associated customer in master file` | app/cbl/COACTUPC.cbl:501 | not set |
| ACCT-STATUS-MUST-BE-YES-NO | WS-RETURN-MSG | `Account Active Status must be Y or N` | app/cbl/COACTUPC.cbl:503 | not set |
| CRED-LIMIT-IS-BLANK | WS-RETURN-MSG | `Credit Limit must be supplied` | app/cbl/COACTUPC.cbl:505 | not set |
| CRED-LIMIT-IS-NOT-VALID | WS-RETURN-MSG | `Credit Limit is not valid` | app/cbl/COACTUPC.cbl:507 | not set |
| THIS-MONTH-NOT-VALID | WS-RETURN-MSG | `Card expiry month must be between 1 and 12` | app/cbl/COACTUPC.cbl:509 | not set |
| THIS-YEAR-NOT-VALID | WS-RETURN-MSG | `Invalid card expiry year` | app/cbl/COACTUPC.cbl:511 | not set |
| DID-NOT-FIND-ACCTCARD-COMBO | WS-RETURN-MSG | `Did not find cards for this search condition` | app/cbl/COACTUPC.cbl:515 | not set |
| COULD-NOT-LOCK-ACCT-FOR-UPDATE | WS-RETURN-MSG | `Could not lock account record for update` | app/cbl/COACTUPC.cbl:517 | 9600-WRITE-PROCESSING L3912 |
| COULD-NOT-LOCK-CUST-FOR-UPDATE | WS-RETURN-MSG | `Could not lock customer record for update` | app/cbl/COACTUPC.cbl:519 | 9600-WRITE-PROCESSING L3939 |
| DATA-WAS-CHANGED-BEFORE-UPDATE | WS-RETURN-MSG | `Record changed by some one else. Please review` | app/cbl/COACTUPC.cbl:521 | 9700-CHECK-CHANGE-IN-REC L4143, 9700-CHECK-CHANGE-IN-REC L4189 |
| LOCKED-BUT-UPDATE-FAILED | WS-RETURN-MSG | `Update of record failed` | app/cbl/COACTUPC.cbl:523 | 9600-WRITE-PROCESSING L4079, 9600-WRITE-PROCESSING L4098 |
| XREF-READ-ERROR | WS-RETURN-MSG | `Error reading Card Data File` | app/cbl/COACTUPC.cbl:525 | not set |
| CODING-TO-BE-DONE | WS-RETURN-MSG | `Looks Good.... so far` | app/cbl/COACTUPC.cbl:527 | not set |

Literals moved or strung into message/error fields:

| Line | Paragraph | Verb | Target | Text |
|---|---|---|---|---|
| L1807 | 1210-EDIT-ACCOUNT | STRING | WS-RETURN-MSG | `Account Number if supplied must be a 11 digit` |
| L1808 | 1210-EDIT-ACCOUNT | STRING | WS-RETURN-MSG | ` Non-Zero Number` |
| L1841 | 1215-EDIT-MANDATORY | STRING | WS-RETURN-MSG | ` must be supplied.` |
| L1869 | 1220-EDIT-YESNO | STRING | WS-RETURN-MSG | ` must be supplied.` |
| L1886 | 1220-EDIT-YESNO | STRING | WS-RETURN-MSG | ` must be Y or N.` |
| L1915 | 1225-EDIT-ALPHA-REQD | STRING | WS-RETURN-MSG | ` must be supplied.` |
| L1941 | 1225-EDIT-ALPHA-REQD | STRING | WS-RETURN-MSG | ` can have alphabets only.` |
| L1972 | 1230-EDIT-ALPHANUM-REQD | STRING | WS-RETURN-MSG | ` must be supplied.` |
| L1999 | 1230-EDIT-ALPHANUM-REQD | STRING | WS-RETURN-MSG | ` can have numbers or alphabets only.` |
| L2047 | 1235-EDIT-ALPHA-OPT | STRING | WS-RETURN-MSG | ` can have alphabets only.` |
| L2095 | 1240-EDIT-ALPHANUM-OPT | STRING | WS-RETURN-MSG | ` can have numbers or alphabets only.` |
| L2126 | 1245-EDIT-NUM-REQD | STRING | WS-RETURN-MSG | ` must be supplied.` |
| L2146 | 1245-EDIT-NUM-REQD | STRING | WS-RETURN-MSG | ` must be all numeric.` |
| L2163 | 1245-EDIT-NUM-REQD | STRING | WS-RETURN-MSG | ` must not be zero.` |
| L2191 | 1250-EDIT-SIGNED-9V2 | STRING | WS-RETURN-MSG | ` must be supplied.` |
| L2209 | 1250-EDIT-SIGNED-9V2 | STRING | WS-RETURN-MSG | ` is not valid` |
| L2254 | EDIT-AREA-CODE | STRING | WS-RETURN-MSG | `: Area code must be supplied.` |
| L2272 | EDIT-AREA-CODE | STRING | WS-RETURN-MSG | `: Area code must be A 3 digit number.` |
| L2286 | EDIT-AREA-CODE | STRING | WS-RETURN-MSG | `: Area code cannot be zero` |
| L2306 | EDIT-AREA-CODE | STRING | WS-RETURN-MSG | `: Not valid North America general purpose area code` |
| L2325 | EDIT-US-PHONE-PREFIX | STRING | WS-RETURN-MSG | `: Prefix code must be supplied.` |
| L2343 | EDIT-US-PHONE-PREFIX | STRING | WS-RETURN-MSG | `: Prefix code must be A 3 digit number.` |
| L2357 | EDIT-US-PHONE-PREFIX | STRING | WS-RETURN-MSG | `: Prefix code cannot be zero` |
| L2378 | EDIT-US-PHONE-LINENUM | STRING | WS-RETURN-MSG | `: Line number code must be supplied.` |
| L2396 | EDIT-US-PHONE-LINENUM | STRING | WS-RETURN-MSG | `: Line number code must be A 4 digit number.` |
| L2410 | EDIT-US-PHONE-LINENUM | STRING | WS-RETURN-MSG | `: Line number code cannot be zero` |
| L2457 | 1265-EDIT-US-SSN | STRING | WS-RETURN-MSG | `: should not be 000, 666, or between 900 and 999` |
| L2503 | 1270-EDIT-US-STATE-CD | STRING | WS-RETURN-MSG | `: is not a valid state code` |
| L2523 | 1275-EDIT-FICO-SCORE | STRING | WS-RETURN-MSG | `: should be between 300 and 850` |
| L2550 | 1280-EDIT-US-STATE-ZIP-CD | STRING | WS-RETURN-MSG | `Invalid zip code for state` |
| L2637 | 2000-DECIDE-ACTION | MOVE | ABEND-MSG | `UNEXPECTED DATA SCENARIO` |
| L3675 | 9200-GETCARDXREF-BYACCT | STRING | WS-RETURN-MSG | `Account:` |
| L3677 | 9200-GETCARDXREF-BYACCT | STRING | WS-RETURN-MSG | ` not found in` |
| L3678 | 9200-GETCARDXREF-BYACCT | STRING | WS-RETURN-MSG | ` Cross ref file.  Resp:` |
| L3680 | 9200-GETCARDXREF-BYACCT | STRING | WS-RETURN-MSG | ` Reas:` |
| L3689 | 9200-GETCARDXREF-BYACCT | MOVE | ERROR-OPNAME | `READ` |
| L3724 | 9300-GETACCTDATA-BYACCT | STRING | WS-RETURN-MSG | `Account:` |
| L3726 | 9300-GETACCTDATA-BYACCT | STRING | WS-RETURN-MSG | ` not found in` |
| L3727 | 9300-GETACCTDATA-BYACCT | STRING | WS-RETURN-MSG | ` Acct Master file.Resp:` |
| L3729 | 9300-GETACCTDATA-BYACCT | STRING | WS-RETURN-MSG | ` Reas:` |
| L3739 | 9300-GETACCTDATA-BYACCT | MOVE | ERROR-OPNAME | `READ` |
| L3774 | 9400-GETCUSTDATA-BYCUST | STRING | WS-RETURN-MSG | `CustId:` |
| L3776 | 9400-GETCUSTDATA-BYCUST | STRING | WS-RETURN-MSG | ` not found` |
| L3777 | 9400-GETCUSTDATA-BYCUST | STRING | WS-RETURN-MSG | ` in customer master.Resp:` |
| L3779 | 9400-GETCUSTDATA-BYCUST | STRING | WS-RETURN-MSG | ` REAS:` |
| L3788 | 9400-GETCUSTDATA-BYCUST | MOVE | ERROR-OPNAME | `READ` |
| L4206 | ABEND-ROUTINE | MOVE | ABEND-MSG | `UNEXPECTED ABEND OCCURRED.` |

#### File I/O

| Line | Paragraph | Operation | File / dataset | Key (RIDFLD) | Record | Options | RESP |
|---|---|---|---|---|---|---|---|
| L3654 | 9200-GETCARDXREF-BYACCT | CICS READ | LIT-CARDXREFNAME-ACCT-PATH = 'CXACAIX' | WS-CARD-RID-ACCT-ID-X len LENGTH OF WS-CARD-RID-ACCT-ID-X | CARD-XREF-RECORD | - | WS-RESP-CD |
| L3703 | 9300-GETACCTDATA-BYACCT | CICS READ | LIT-ACCTFILENAME = 'ACCTDAT' | WS-CARD-RID-ACCT-ID-X len LENGTH OF WS-CARD-RID-ACCT-ID-X | ACCOUNT-RECORD | - | WS-RESP-CD |
| L3753 | 9400-GETCUSTDATA-BYCUST | CICS READ | LIT-CUSTFILENAME = 'CUSTDAT' | WS-CARD-RID-CUST-ID-X len LENGTH OF WS-CARD-RID-CUST-ID-X | CUSTOMER-RECORD | - | WS-RESP-CD |
| L3894 | 9600-WRITE-PROCESSING | CICS READ | LIT-ACCTFILENAME = 'ACCTDAT' | WS-CARD-RID-ACCT-ID-X len LENGTH OF WS-CARD-RID-ACCT-ID-X | ACCOUNT-RECORD | UPDATE | WS-RESP-CD |
| L3921 | 9600-WRITE-PROCESSING | CICS READ | LIT-CUSTFILENAME = 'CUSTDAT' | WS-CARD-RID-CUST-ID-X len LENGTH OF WS-CARD-RID-CUST-ID-X | CUSTOMER-RECORD | UPDATE | WS-RESP-CD |
| L4065 | 9600-WRITE-PROCESSING | CICS REWRITE | LIT-ACCTFILENAME = 'ACCTDAT' | - | ACCT-UPDATE-RECORD | - | WS-RESP-CD |
| L4085 | 9600-WRITE-PROCESSING | CICS REWRITE | LIT-CUSTFILENAME = 'CUSTDAT' | - | CUST-UPDATE-RECORD | - | WS-RESP-CD |

#### CICS program control and terminal I/O

| Line | Paragraph | Command | Options |
|---|---|---|---|
| L862 | 0000-MAIN | HANDLE | ABEND LABEL(ABEND-ROUTINE) |
| L952 | 0000-MAIN | SYNCPOINT |  |
| L956 | 0000-MAIN | XCTL | PROGRAM(CDEMO-TO-PROGRAM) COMMAREA(CARDDEMO-COMMAREA) |
| L1015 | COMMON-RETURN | RETURN | TRANSID(LIT-THISTRANID) COMMAREA(WS-COMMAREA) LENGTH(LENGTH OF WS-COMMAREA) |
| L1040 | 1100-RECEIVE-MAP | RECEIVE | MAP(LIT-THISMAP) MAPSET(LIT-THISMAPSET) INTO(CACTUPAI) |
| L3594 | 3400-SEND-SCREEN | SEND | MAP(CCARD-NEXT-MAP) MAPSET(CCARD-NEXT-MAPSET) FROM(CACTUPAO) CURSOR ERASE FREEKB |
| L4099 | 9600-WRITE-PROCESSING | SYNCPOINT | ROLLBACK |
| L4211 | ABEND-ROUTINE | SEND | FROM(ABEND-DATA) LENGTH(LENGTH OF ABEND-DATA) ERASE |
| L4218 | ABEND-ROUTINE | HANDLE | ABEND CANCEL |
| L4222 | ABEND-ROUTINE | ABEND | ABCODE('9999') |

#### Arithmetic

| Line | Paragraph | Statement | Receiving field: PIC | ROUNDED | ON SIZE ERROR |
|---|---|---|---|---|---|
| L1079 | 1100-RECEIVE-MAP | `COMPUTE ACUP-NEW-CREDIT-LIMIT-N = FUNCTION NUMVAL-C ( ACRDLIMI OF CACTUPAI )` | ACUP-NEW-CREDIT-LIMIT-N: S9(10)V99 | no | no |
| L1093 | 1100-RECEIVE-MAP | `COMPUTE ACUP-NEW-CASH-CREDIT-LIMIT-N = FUNCTION NUMVAL-C ( ACSHLIMI OF CACTUPAI )` | ACUP-NEW-CASH-CREDIT-LIMIT-N: S9(10)V99 | no | no |
| L1107 | 1100-RECEIVE-MAP | `COMPUTE ACUP-NEW-CURR-BAL-N = FUNCTION NUMVAL-C(ACUP-NEW-CURR-BAL-X)` | ACUP-NEW-CURR-BAL-N: S9(10)V99 | no | no |
| L1121 | 1100-RECEIVE-MAP | `COMPUTE ACUP-NEW-CURR-CYC-CREDIT-N = FUNCTION NUMVAL-C ( ACRCYCRI OF CACTUPAI )` | ACUP-NEW-CURR-CYC-CREDIT-N: S9(10)V99 | no | no |
| L1135 | 1100-RECEIVE-MAP | `COMPUTE ACUP-NEW-CURR-CYC-DEBIT-N = FUNCTION NUMVAL-C ( ACRCYDBI OF CACTUPAI )` | ACUP-NEW-CURR-CYC-DEBIT-N: S9(10)V99 | no | no |

#### Calls, abend and return-code handling

| Line | Paragraph | Statement |
|---|---|---|
| L862 | 0000-MAIN | `EXEC CICS HANDLE ABEND LABEL(ABEND-ROUTINE) END-EXEC` |
| L2635 | 2000-DECIDE-ACTION | `MOVE '0001' TO ABEND-CODE` |
| L4218 | ABEND-ROUTINE | `EXEC CICS HANDLE ABEND CANCEL END-EXEC` |
| L4222 | ABEND-ROUTINE | `EXEC CICS ABEND ABCODE('9999') END-EXEC` |

#### Screen `COACTUP` (`app/bms/COACTUP.bms`)

Maps: CACTUPA (line 25, SIZE=(24,80))

Named fields (unnamed DFHMDF literals are labels):

| Field | BMS line | POS | LEN | ATTRB | Colour / HILIGHT | Initial / PICIN / PICOUT |
|---|---|---|---|---|---|---|
| TRNNAME | 34 | (1,7) | 4 | ASKIP,FSET,NORM | BLUE | - |
| TITLE01 | 38 | (1,21) | 40 | ASKIP,NORM | YELLOW | - |
| CURDATE | 47 | (1,71) | 8 | ASKIP,NORM | BLUE | 'mm/dd/yy' |
| PGMNAME | 57 | (2,7) | 8 | ASKIP,NORM | BLUE | - |
| TITLE02 | 61 | (2,21) | 40 | ASKIP,NORM | YELLOW | - |
| CURTIME | 70 | (2,71) | 8 | ASKIP,NORM | BLUE | 'hh:mm:ss' |
| ACCTSID | 84 | (5,38) | 11 | IC,UNPROT | UNDERLINE | - |
| ACSTTUS | 94 | (5,70) | 1 | UNPROT | UNDERLINE | - |
| OPNYEAR | 104 | (6,17) | 4 | FSET,UNPROT | UNDERLINE | - |
| OPNMON | 112 | (6,24) | 2 | UNPROT | UNDERLINE | - |
| OPNDAY | 120 | (6,29) | 2 | UNPROT | UNDERLINE | - |
| ACRDLIM | 132 | (6,61) | 15 | FSET,UNPROT | UNDERLINE | - |
| EXPYEAR | 142 | (7,17) | 4 | UNPROT | UNDERLINE | - |
| EXPMON | 150 | (7,24) | 2 | UNPROT | UNDERLINE | - |
| EXPDAY | 158 | (7,29) | 2 | UNPROT | UNDERLINE | - |
| ACSHLIM | 170 | (7,61) | 15 | FSET,UNPROT | UNDERLINE | - |
| RISYEAR | 180 | (8,17) | 4 | UNPROT | UNDERLINE | - |
| RISMON | 188 | (8,24) | 2 | UNPROT | UNDERLINE | - |
| RISDAY | 196 | (8,29) | 2 | UNPROT | UNDERLINE | - |
| ACURBAL | 208 | (8,61) | 15 | FSET,UNPROT | UNDERLINE | - |
| ACRCYCR | 219 | (9,61) | 15 | FSET,UNPROT | UNDERLINE | - |
| AADDGRP | 229 | (10,23) | 10 | UNPROT | UNDERLINE | - |
| ACRCYDB | 240 | (10,61) | 15 | FSET,UNPROT | UNDERLINE | - |
| ACSTNUM | 254 | (12,23) | 9 | UNPROT | UNDERLINE | - |
| ACTSSN1 | 264 | (12,55) | 3 | UNPROT | UNDERLINE | '999' |
| ACTSSN2 | 272 | (12,61) | 2 | UNPROT | UNDERLINE | '99' |
| ACTSSN3 | 280 | (12,66) | 4 | UNPROT | UNDERLINE | '9999' |
| DOBYEAR | 291 | (13,23) | 4 | UNPROT | UNDERLINE | - |
| DOBMON | 299 | (13,30) | 2 | UNPROT | UNDERLINE | - |
| DOBDAY | 307 | (13,35) | 2 | UNPROT | UNDERLINE | - |
| ACSTFCO | 318 | (13,62) | 3 | UNPROT | UNDERLINE | - |
| ACSFNAM | 336 | (15,1) | 25 | UNPROT | UNDERLINE | - |
| ACSMNAM | 342 | (15,28) | 25 | UNPROT | UNDERLINE | - |
| ACSLNAM | 348 | (15,55) | 25 | UNPROT | UNDERLINE | - |
| ACSADL1 | 356 | (16,10) | 50 | UNPROT | UNDERLINE | - |
| ACSSTTE | 366 | (16,73) | 2 | UNPROT | UNDERLINE | - |
| ACSADL2 | 372 | (17,10) | 50 | UNPROT | UNDERLINE | - |
| ACSZIPC | 382 | (17,73) | 5 | UNPROT | UNDERLINE | - |
| ACSCITY | 392 | (18,10) | 50 | UNPROT | UNDERLINE | - |
| ACSCTRY | 402 | (18,73) | 3 | UNPROT | UNDERLINE | - |
| ACSPH1A | 412 | (19,10) | 3 | UNPROT | UNDERLINE | - |
| ACSPH1B | 417 | (19,14) | 3 | UNPROT | UNDERLINE | - |
| ACSPH1C | 422 | (19,18) | 4 | UNPROT | UNDERLINE | - |
| ACSGOVT | 433 | (19,58) | 20 | UNPROT | UNDERLINE | - |
| ACSPH2A | 443 | (20,10) | 3 | UNPROT | UNDERLINE | - |
| ACSPH2B | 448 | (20,14) | 3 | UNPROT | UNDERLINE | - |
| ACSPH2C | 453 | (20,18) | 4 | UNPROT | UNDERLINE | - |
| ACSEFTC | 464 | (20,41) | 10 | UNPROT | UNDERLINE | - |
| ACSPFLG | 474 | (20,78) | 1 | UNPROT | UNDERLINE | - |
| INFOMSG | 480 | (22,23) | 45 | ASKIP | NEUTRAL OFF | - |
| ERRMSG | 489 | (23,1) | 78 | ASKIP,BRT,FSET | RED | - |
| FKEYS | 493 | (24,1) | 21 | ASKIP,NORM | YELLOW | 'ENTER=Process F3=Exit' |
| FKEY05 | 498 | (24,23) | 7 | ASKIP,DRK | YELLOW | 'F5=Save' |
| FKEY12 | 503 | (24,31) | 10 | ASKIP,DRK | YELLOW | 'F12=Cancel' |

Screen labels: `Tran:` ((1,1), line 29); `Date:` ((1,65), line 42); `Prog:` ((2,1), line 52); `Time:` ((2,65), line 65); `Update Account` ((4,33), line 75); `Account Number :` ((5,19), line 79); `Active Y/N:` ((5,57), line 90); `Opened :` ((6,8), line 100); `-` ((6,22), line 109); `-` ((6,27), line 117); `Credit Limit        :` ((6,39), line 127); `Expiry :` ((7,8), line 138); `-` ((7,22), line 147); `-` ((7,27), line 155); `Cash credit Limit   :` ((7,39), line 165); `Reissue:` ((8,8), line 176); `-` ((8,22), line 185); `-` ((8,27), line 193); `Current Balance     :` ((8,39), line 203); `Current Cycle Credit:` ((9,39), line 214); `Account Group:` ((10,8), line 225); `Current Cycle Debit :` ((10,39), line 235); `Customer Details` ((11,32), line 246); `Customer id  :` ((12,8), line 250); `SSN:` ((12,49), line 260); `-` ((12,59), line 269); `-` ((12,64), line 277); `Date of birth:` ((13,8), line 287); `-` ((13,28), line 296); `-` ((13,33), line 304); `FICO Score:` ((13,49), line 314); `First Name` ((14,1), line 324); `Middle Name:` ((14,28), line 328); `Last Name :` ((14,55), line 332); `Address:` ((16,1), line 352); `State` ((16,63), line 362); `Zip` ((17,63), line 378); `City` ((18,1), line 388); `Country` ((18,63), line 398); `Phone 1:` ((19,1), line 408); `Government Issued Id Ref    :` ((19,24), line 429); `Phone 2:` ((20,1), line 439); `EFT Account Id:` ((20,24), line 460); `Primary Card Holder Y/N:` ((20,53), line 470)

Program-side attribute, colour and cursor settings on map fields:

| Line | Paragraph | Field | Setting | Value |
|---|---|---|---|---|
| L2996 | 3300-SETUP-SCREEN-ATTRS | ACCTSID | attribute | DFHBMFSE |
| L3005 | 3300-SETUP-SCREEN-ATTRS | ACCTSID | attribute | DFHBMFSE |
| L3012 | 3300-SETUP-SCREEN-ATTRS | ACSTTUS | cursor (length -1) | -1 |
| L3015 | 3300-SETUP-SCREEN-ATTRS | ACCTSID | cursor (length -1) | -1 |
| L3019 | 3300-SETUP-SCREEN-ATTRS | ACSTTUS | cursor (length -1) | -1 |
| L3023 | 3300-SETUP-SCREEN-ATTRS | OPNYEAR | cursor (length -1) | -1 |
| L3027 | 3300-SETUP-SCREEN-ATTRS | OPNMON | cursor (length -1) | -1 |
| L3031 | 3300-SETUP-SCREEN-ATTRS | OPNDAY | cursor (length -1) | -1 |
| L3035 | 3300-SETUP-SCREEN-ATTRS | ACRDLIM | cursor (length -1) | -1 |
| L3039 | 3300-SETUP-SCREEN-ATTRS | EXPYEAR | cursor (length -1) | -1 |
| L3043 | 3300-SETUP-SCREEN-ATTRS | EXPMON | cursor (length -1) | -1 |
| L3047 | 3300-SETUP-SCREEN-ATTRS | EXPDAY | cursor (length -1) | -1 |
| L3051 | 3300-SETUP-SCREEN-ATTRS | ACSHLIM | cursor (length -1) | -1 |
| L3055 | 3300-SETUP-SCREEN-ATTRS | RISYEAR | cursor (length -1) | -1 |
| L3059 | 3300-SETUP-SCREEN-ATTRS | RISMON | cursor (length -1) | -1 |
| L3063 | 3300-SETUP-SCREEN-ATTRS | RISDAY | cursor (length -1) | -1 |
| L3068 | 3300-SETUP-SCREEN-ATTRS | ACURBAL | cursor (length -1) | -1 |
| L3072 | 3300-SETUP-SCREEN-ATTRS | ACRCYCR | cursor (length -1) | -1 |
| L3076 | 3300-SETUP-SCREEN-ATTRS | ACRCYDB | cursor (length -1) | -1 |
| L3080 | 3300-SETUP-SCREEN-ATTRS | ACTSSN1 | cursor (length -1) | -1 |
| L3084 | 3300-SETUP-SCREEN-ATTRS | ACTSSN2 | cursor (length -1) | -1 |
| L3088 | 3300-SETUP-SCREEN-ATTRS | ACTSSN3 | cursor (length -1) | -1 |
| L3092 | 3300-SETUP-SCREEN-ATTRS | DOBYEAR | cursor (length -1) | -1 |
| L3096 | 3300-SETUP-SCREEN-ATTRS | DOBMON | cursor (length -1) | -1 |
| L3100 | 3300-SETUP-SCREEN-ATTRS | DOBDAY | cursor (length -1) | -1 |
| L3104 | 3300-SETUP-SCREEN-ATTRS | ACSTFCO | cursor (length -1) | -1 |
| L3108 | 3300-SETUP-SCREEN-ATTRS | ACSFNAM | cursor (length -1) | -1 |
| L3111 | 3300-SETUP-SCREEN-ATTRS | ACSMNAM | cursor (length -1) | -1 |
| L3115 | 3300-SETUP-SCREEN-ATTRS | ACSLNAM | cursor (length -1) | -1 |
| L3119 | 3300-SETUP-SCREEN-ATTRS | ACSADL1 | cursor (length -1) | -1 |
| L3123 | 3300-SETUP-SCREEN-ATTRS | ACSSTTE | cursor (length -1) | -1 |
| L3128 | 3300-SETUP-SCREEN-ATTRS | ACSZIPC | cursor (length -1) | -1 |
| L3132 | 3300-SETUP-SCREEN-ATTRS | ACSCITY | cursor (length -1) | -1 |
| L3136 | 3300-SETUP-SCREEN-ATTRS | ACSCTRY | cursor (length -1) | -1 |
| L3140 | 3300-SETUP-SCREEN-ATTRS | ACSPH1A | cursor (length -1) | -1 |
| L3143 | 3300-SETUP-SCREEN-ATTRS | ACSPH1B | cursor (length -1) | -1 |
| L3146 | 3300-SETUP-SCREEN-ATTRS | ACSPH1C | cursor (length -1) | -1 |
| L3150 | 3300-SETUP-SCREEN-ATTRS | ACSPH2A | cursor (length -1) | -1 |
| L3153 | 3300-SETUP-SCREEN-ATTRS | ACSPH2B | cursor (length -1) | -1 |
| L3156 | 3300-SETUP-SCREEN-ATTRS | ACSPH2C | cursor (length -1) | -1 |
| L3160 | 3300-SETUP-SCREEN-ATTRS | ACSEFTC | cursor (length -1) | -1 |
| L3164 | 3300-SETUP-SCREEN-ATTRS | ACSPFLG | cursor (length -1) | -1 |
| L3166 | 3300-SETUP-SCREEN-ATTRS | ACCTSID | cursor (length -1) | -1 |
| L3172 | 3300-SETUP-SCREEN-ATTRS | ACCTSID | colour | DFHDFCOL |
| L3177 | 3300-SETUP-SCREEN-ATTRS | ACCTSID | colour | DFHRED |
| L3183 | 3300-SETUP-SCREEN-ATTRS | ACCTSID | colour | DFHRED |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACCTSID | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACSTTUS | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACRDLIM | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACSHLIM | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACURBAL | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACRCYCR | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACRCYDB | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | OPNYEAR | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | OPNMON | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | OPNDAY | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | EXPYEAR | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | EXPMON | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | EXPDAY | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | RISYEAR | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | RISMON | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | RISDAY | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | AADDGRP | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACSTNUM | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACTSSN1 | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACTSSN2 | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACTSSN3 | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACSTFCO | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | DOBYEAR | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | DOBMON | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | DOBDAY | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACSFNAM | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACSMNAM | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACSLNAM | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACSADL1 | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACSADL2 | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACSCITY | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACSSTTE | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACSZIPC | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACSCTRY | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACSPH1A | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACSPH1B | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACSPH1C | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACSPH2A | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACSPH2B | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACSPH2C | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACSGOVT | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACSEFTC | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | ACSPFLG | attribute | DFHBMPRF |
| L3442 | 3310-PROTECT-ALL-ATTRS | INFOMSG | attribute | DFHBMPRF |
| L3502 | 3320-UNPROTECT-FEW-ATTRS | ACSTTUS | attribute | DFHBMFSE |
| L3502 | 3320-UNPROTECT-FEW-ATTRS | ACRDLIM | attribute | DFHBMFSE |
| L3502 | 3320-UNPROTECT-FEW-ATTRS | ACSHLIM | attribute | DFHBMFSE |
| L3502 | 3320-UNPROTECT-FEW-ATTRS | ACURBAL | attribute | DFHBMFSE |
| L3502 | 3320-UNPROTECT-FEW-ATTRS | ACRCYCR | attribute | DFHBMFSE |
| L3502 | 3320-UNPROTECT-FEW-ATTRS | ACRCYDB | attribute | DFHBMFSE |
| L3502 | 3320-UNPROTECT-FEW-ATTRS | OPNYEAR | attribute | DFHBMFSE |
| L3502 | 3320-UNPROTECT-FEW-ATTRS | OPNMON | attribute | DFHBMFSE |
| L3502 | 3320-UNPROTECT-FEW-ATTRS | OPNDAY | attribute | DFHBMFSE |
| L3502 | 3320-UNPROTECT-FEW-ATTRS | EXPYEAR | attribute | DFHBMFSE |
| L3502 | 3320-UNPROTECT-FEW-ATTRS | EXPMON | attribute | DFHBMFSE |
| L3502 | 3320-UNPROTECT-FEW-ATTRS | EXPDAY | attribute | DFHBMFSE |
| L3502 | 3320-UNPROTECT-FEW-ATTRS | RISYEAR | attribute | DFHBMFSE |
| L3502 | 3320-UNPROTECT-FEW-ATTRS | RISMON | attribute | DFHBMFSE |
| L3502 | 3320-UNPROTECT-FEW-ATTRS | RISDAY | attribute | DFHBMFSE |
| L3502 | 3320-UNPROTECT-FEW-ATTRS | DOBYEAR | attribute | DFHBMFSE |
| L3502 | 3320-UNPROTECT-FEW-ATTRS | DOBMON | attribute | DFHBMFSE |
| L3502 | 3320-UNPROTECT-FEW-ATTRS | DOBDAY | attribute | DFHBMFSE |
| L3502 | 3320-UNPROTECT-FEW-ATTRS | AADDGRP | attribute | DFHBMFSE |
| L3531 | 3320-UNPROTECT-FEW-ATTRS | ACSTNUM | attribute | DFHBMPRF |
| L3532 | 3320-UNPROTECT-FEW-ATTRS | ACTSSN1 | attribute | DFHBMFSE |
| L3532 | 3320-UNPROTECT-FEW-ATTRS | ACTSSN2 | attribute | DFHBMFSE |
| L3532 | 3320-UNPROTECT-FEW-ATTRS | ACTSSN3 | attribute | DFHBMFSE |
| L3532 | 3320-UNPROTECT-FEW-ATTRS | ACSTFCO | attribute | DFHBMFSE |
| L3532 | 3320-UNPROTECT-FEW-ATTRS | ACSFNAM | attribute | DFHBMFSE |
| L3532 | 3320-UNPROTECT-FEW-ATTRS | ACSMNAM | attribute | DFHBMFSE |
| L3532 | 3320-UNPROTECT-FEW-ATTRS | ACSLNAM | attribute | DFHBMFSE |
| L3532 | 3320-UNPROTECT-FEW-ATTRS | ACSADL1 | attribute | DFHBMFSE |
| L3532 | 3320-UNPROTECT-FEW-ATTRS | ACSADL2 | attribute | DFHBMFSE |
| L3532 | 3320-UNPROTECT-FEW-ATTRS | ACSCITY | attribute | DFHBMFSE |
| L3532 | 3320-UNPROTECT-FEW-ATTRS | ACSSTTE | attribute | DFHBMFSE |
| L3532 | 3320-UNPROTECT-FEW-ATTRS | ACSZIPC | attribute | DFHBMFSE |
| L3547 | 3320-UNPROTECT-FEW-ATTRS | ACSCTRY | attribute | DFHBMPRF |
| L3549 | 3320-UNPROTECT-FEW-ATTRS | ACSPH1A | attribute | DFHBMFSE |
| L3549 | 3320-UNPROTECT-FEW-ATTRS | ACSPH1B | attribute | DFHBMFSE |
| L3549 | 3320-UNPROTECT-FEW-ATTRS | ACSPH1C | attribute | DFHBMFSE |
| L3553 | 3320-UNPROTECT-FEW-ATTRS | ACSPH2A | attribute | DFHBMFSE |
| L3553 | 3320-UNPROTECT-FEW-ATTRS | ACSPH2B | attribute | DFHBMFSE |
| L3553 | 3320-UNPROTECT-FEW-ATTRS | ACSPH2C | attribute | DFHBMFSE |
| L3553 | 3320-UNPROTECT-FEW-ATTRS | ACSGOVT | attribute | DFHBMFSE |
| L3553 | 3320-UNPROTECT-FEW-ATTRS | ACSEFTC | attribute | DFHBMFSE |
| L3553 | 3320-UNPROTECT-FEW-ATTRS | ACSPFLG | attribute | DFHBMFSE |
| L3560 | 3320-UNPROTECT-FEW-ATTRS | INFOMSG | attribute | DFHBMPRF |
| L3568 | 3390-SETUP-INFOMSG-ATTRS | INFOMSG | attribute | DFHBMDAR |
| L3570 | 3390-SETUP-INFOMSG-ATTRS | INFOMSG | attribute | DFHBMASB |
| L3575 | 3390-SETUP-INFOMSG-ATTRS | FKEY12 | attribute | DFHBMASB |
| L3579 | 3390-SETUP-INFOMSG-ATTRS | FKEY05 | attribute | DFHBMASB |
| L3580 | 3390-SETUP-INFOMSG-ATTRS | FKEY12 | attribute | DFHBMASB |
