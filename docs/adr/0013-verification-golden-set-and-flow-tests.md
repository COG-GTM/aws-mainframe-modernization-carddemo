# ADR-0013: Verification: golden-set batch diff and UI flow tests

## Status
Accepted (plan step s2.1; decision d-validation)

## Context
There is no CICS region or z/OS to compare against; GnuCOBOL can run the batch programs (prior-work-lessons §7).

## Decision
- Batch: reference = unmodified COBOL under GnuCOBOL 3.1 with checked-in compile shims and a frozen clock; compare
  outputs byte for byte (fixed-width field by field from the shared layout); only the masks listed in
  prior-work-lessons §7 are allowed. Edge-case inputs per trap.
- Online: Playwright flow tests drive each of the 17 screens through the Compose stack (sign-on → menu → screen →
  PF3 back), named after program and paragraph; messages asserted against the COBOL text.
- Service tests on PostgreSQL via Testcontainers; contract tests on the committed OpenAPI specs.
- Deliberate deviations get a reviewed expected diff and an entry in `docs/migration/residual-risks.md`.

## Consequences
Every functional PR shows golden-set or flow-test output; CICS-only behaviour stays in the residual-risk log.
