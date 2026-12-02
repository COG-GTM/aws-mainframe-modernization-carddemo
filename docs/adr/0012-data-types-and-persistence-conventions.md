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
  them (L8). Two timestamp formats kept with a provenance column (L7).
- Text keys `COLLATE "C"`, ASCII order (L11, L12). AIX → non-unique index ordered by `(key, insert_seq)` (L13).
- TRAN-ID: PostgreSQL sequence, zero-padded to 16, started past the highest loaded numeric id (L14).
- Flyway scripts `V<n>__<desc>.sql` per service in `src/main/resources/db/migration`; one history table per schema.
- Fixed-width file codec (zoned overpunch, COMP, COMP-3, EBCDIC Cp037) in `carddemo-common`, driven by one layout
  definition per copybook shared with the golden-set comparer (L4–L6, L9).

## Consequences
Behaviour matches COBOL storage semantics; schema changes stay reviewable SQL.
