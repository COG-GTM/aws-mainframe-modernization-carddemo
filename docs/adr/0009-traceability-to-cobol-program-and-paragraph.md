# ADR-0009: Traceability to COBOL program and paragraph

## Status
Accepted (plan step s2.1)

## Context
Parity reviews need to find the COBOL behind every Java method and the Java behind every paragraph. `inventory.json`
lists each program's paragraphs (`programs[].paragraphs`).

## Decision
- `carddemo-common` provides `@CobolSource(program, paragraph = "", note = "")` (type and method, repeatable),
  `@NoCobolSource(reason)` for infrastructure classes, `@CobolRecord(copybook, record)` for entities and
  `@CobolField(name)` for fields.
- Every class under `com.carddemo` has `@CobolSource` or `@NoCobolSource`; every public service/processor method has a
  method-level `@CobolSource`. Example: `@CobolSource(program = "CBACT04C", paragraph = "1300-COMPUTE-INTEREST")`.
- An ArchUnit test per module fails the build on a missing annotation or on a program/paragraph not in
  `docs/migration/inventory.json`.
- React screens start with `/** @cobol <PROGRAM> <PARAGRAPH> */`; a Vitest check validates the names.
- Tests are named `PROGRAM_PARAGRAPH_behaviour`; a generated coverage matrix maps paragraphs to tests.

## Consequences
Traceability is checked by the build rather than by review; renaming a paragraph reference needs the inventory to
agree.
