# CSUTLDPY business rules

Shared date-edit paragraphs COPYed into the PROCEDURE DIVISION (`app/cbl/COACTUPC.cbl:4232`). Working storage is CSUTLDWY
(`app/cpy/CSUTLDWY.cpy`). The caller moves the date to WS-EDIT-DATE-CCYYMMDD (`X(8)` `CCYYMMDD`, `app/cpy/CSUTLDWY.cpy:4`)
and the field label to WS-EDIT-VARIABLE-NAME, then runs `PERFORM EDIT-DATE-CCYYMMDD THRU EDIT-DATE-CCYYMMDD-EXIT`. That range
(L18-330) falls through every edit paragraph in order. Each message is the trimmed label followed by the literal, and only the
first message is kept (`IF WS-RETURN-MSG-OFF`). Flags: WS-EDIT-DATE-FLGS has one byte each for year, month and day: LOW-VALUES
means valid, `0` not ok, `B` blank. WS-EDIT-DATE-IS-VALID means all three are LOW-VALUES (`app/cpy/CSUTLDWY.cpy:43-57`).

## Business rules

| Paragraph | Rule | Message | Source |
|---|---|---|---|
| EDIT-DATE-CCYYMMDD | Entry point: sets WS-EDIT-DATE-IS-INVALID (`000`), then falls through to EDIT-YEAR-CCYY. | - | L18-20 |
| EDIT-YEAR-CCYY | Year starts as not ok. Blank (LOW-VALUES/spaces): INPUT-ERROR, FLG-YEAR-BLANK. | `: Year must be supplied.` | L25-42 |
| EDIT-YEAR-CCYY | Not numeric: INPUT-ERROR, FLG-YEAR-NOT-OK. | `must be 4 digit number.` | L48-58 |
| EDIT-YEAR-CCYY | The century must be `20` (THIS-CENTURY) or `19` (LAST-CENTURY) (`app/cpy/CSUTLDWY.cpy:9-10`). Otherwise: | `: Century is not valid.` | L70-83 |
| EDIT-YEAR-CCYY | Otherwise FLG-YEAR-ISVALID. Every failure does GO TO EDIT-YEAR-CCYY-EXIT, so the month edit still runs. | - | L86-89 |
| EDIT-MONTH | Month starts as not ok. Blank: FLG-MONTH-BLANK. | `: Month must be supplied.` | L91-105 |
| EDIT-MONTH | WS-EDIT-DATE-MM-N must be 1 through 12 (WS-VALID-MONTH, `app/cpy/CSUTLDWY.cpy:19-20`). Then `FUNCTION TEST-NUMVAL` must be 0 and NUMVAL converts it. Otherwise: | `: Month must be a number between 1 and 12.` | L111-140 |
| EDIT-MONTH | Otherwise FLG-MONTH-ISVALID. | - | L143-146 |
| EDIT-DAY | Day starts as **valid** (unlike year and month). Blank: INPUT-ERROR, FLG-DAY-BLANK. | `: Day must be supplied.` | L150-165 |
| EDIT-DAY | TEST-NUMVAL must be 0 (then NUMVAL) and the day must be 1 through 31 (WS-VALID-DAY, `app/cpy/CSUTLDWY.cpy:28-29`). Otherwise: | `:day must be a number between 1 and 31.` | L170-199 |
| EDIT-DAY-MONTH-YEAR | Day 31 in a month outside 1, 3, 5, 7, 8, 10, 12 (`app/cpy/CSUTLDWY.cpy:21-23`): day and month not ok, GO TO EDIT-DATE-CCYYMMDD-EXIT. | `:Cannot have 31 days in this month.` | L209-225 |
| EDIT-DAY-MONTH-YEAR | February 30: | `:Cannot have 30 days in this month.` | L228-240 |
| EDIT-DAY-MONTH-YEAR | February 29: the divisor is 400 when YY = `00`, else 4. `DIVIDE CCYY BY divisor GIVING ... REMAINDER`; a non-zero remainder means not a leap year, so day, month and year are not ok. | `:Not a leap year.Cannot have 29 days in this month.` | L243-270 |
| EDIT-DAY-MONTH-YEAR | If any earlier edit failed (flags not all LOW-VALUES), GO TO EDIT-DATE-CCYYMMDD-EXIT, which skips the LE check. | - | L274-278 |
| EDIT-DATE-LE | `CALL 'CSUTLDTC' USING date, 'YYYYMMDD', result` ([CSUTLDTC](CSUTLDTC.md)). Severity not 0: day, month and year not ok; message = label + ` validation error Sev code: ` + severity + ` Message code: ` + message number. Otherwise, with no INPUT-ERROR, FLG-DAY-ISVALID. The date and format arguments are 8 bytes each (`app/cpy/CSUTLDWY.cpy:4`, `app/cpy/CSUTLDWY.cpy:58`), but CSUTLDTC reads 10 bytes from each (`app/cbl/CSUTLDTC.cbl:84-85`), so 2 bytes of the next storage are passed as well. **Assumption:** the port passes the 8-character date and mask only; confirm with CSUTLDTC golden cases. | ` validation error Sev code: ` | L284-321 |
| EDIT-DATE-LE-EXIT | Execution falls through the EXIT to L327, which sets WS-EDIT-DATE-IS-VALID (all three flags LOW-VALUES) on every path that reaches EDIT-DATE-LE, **including a CSUTLDTC failure** (GO TO EDIT-DATE-LE-EXIT, L315). INPUT-ERROR and WS-RETURN-MSG stay set, so a caller that tests INPUT-ERROR still rejects the date, but the field flags read as valid. | - | L323-327 |
| EDIT-DATE-OF-BIRTH | Separate PERFORM after a valid date. `INTEGER-OF-DATE(today) > INTEGER-OF-DATE(date)` passes, so today and future dates fail: day, month and year not ok. | `:cannot be in the future` | L341-367 |

- Unlike CSUTLDTC (2513 accepted by its online callers), this copybook treats any non-zero severity as an error (L298).
- **Assumption:** the century rule (only 19xx and 20xx) and the strict "before today" date-of-birth rule are parity rules; keep them in the port.

<!-- BEGIN GENERATED SOURCE FACTS: do not edit below this line -->

## Source facts

Source: `app/cpy/CSUTLDPY.cpy` (375 lines). COPYed into the PROCEDURE DIVISION of: [COACTUPC](COACTUPC.md) (L4232).

| Paragraph | Lines |
|---|---|
| EDIT-DATE-CCYYMMDD | L18-20 |
| EDIT-YEAR-CCYY | L25-87 |
| EDIT-YEAR-CCYY-EXIT | L88-90 |
| EDIT-MONTH | L91-144 |
| EDIT-MONTH-EXIT | L145-147 |
| EDIT-DAY | L150-204 |
| EDIT-DAY-EXIT | L205-207 |
| EDIT-DAY-MONTH-YEAR | L209-279 |
| EDIT-DAY-MONTH-YEAR-EXIT | L280-282 |
| EDIT-DATE-LE | L284-321 |
| EDIT-DATE-LE-EXIT | L323-328 |
| EDIT-DATE-CCYYMMDD-EXIT | L329-331 |
| EDIT-DATE-OF-BIRTH | L341-369 |
| EDIT-DATE-OF-BIRTH-EXIT | L370-372 |
