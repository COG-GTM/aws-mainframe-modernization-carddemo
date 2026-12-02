# ADR-0012: Data types and persistence conventions

## Status
Accepted (plan step s2.1)

## Context
`prior-work-lessons.md` §1–§3 list the representation and ordering traps (L1–L19) the old ports hit.

## Decision
- Money: `BigDecimal`, scale from the picture, `RoundingMode.DOWN` on every store into a `V99` field (L1); no
  `double`. Columns and `@Digits` sized from the field the value lands in (L2).
- `PIC 9(n)` ids: `BIGINT` + `CHECK` on the picture range; JSON as zero-padded strings (L3).
- `PIC X(n)` text: `VARCHAR(n)` trimmed on load, all-blank → null (L10); dates as `DATE` only where COBOL validates
  them (L8).
- Timestamps that are `PIC X(26)` text in the record (`TRAN-ORIG-TS`, `TRAN-PROC-TS`) keep their original 26 bytes in
  a `CHAR(26)` column per field, written as received (DALYTRAN, CBIMPORT, COTRN02C's date-only input, CBACT04C's DB2
  format) and exported unchanged. A nullable `TIMESTAMP` column next to each, parsed when the text is a valid
  timestamp, is for display and date arithmetic only. The TRAN-PROC-TS alternate index and every key-order read use
  the verbatim text (`COLLATE "C"`, then insert sequence), so distinct byte strings stay distinct keys as in TRANIDX. Where COBOL or its JCL selects on a text slice (TRANREPT's
  SORT `INCLUDE` on `TRAN-PROC-TS` bytes 1–10, CBTRN02C's `(1:10)` compares), the query uses the same slice of the
  text column, so date-only and unparseable values are selected exactly as on the mainframe. Nothing is re-rendered from the typed column, so mixed
  formats survive a round trip (L7).
- Text keys `COLLATE "C"`, ASCII order (L11, L12). AIX → non-unique index ordered by `(key, insert_seq)` (L13).
- TRAN-ID: PostgreSQL sequence, zero-padded to 16, started past the highest loaded numeric id (L14).
- Flyway scripts `V<n>__<desc>.sql` per service in `src/main/resources/db/migration`; one history table per schema.
- Fixed-width file codec (zoned overpunch, COMP, COMP-3, EBCDIC Cp037) in `carddemo-common`, driven by one layout
  definition per copybook shared with the golden-set comparer (L4–L6, L9).

## Consequences
Behaviour matches COBOL storage semantics; schema changes stay reviewable SQL.
