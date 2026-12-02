# ADR-0001: Record architecture decisions

## Status
Accepted (plan step s2.1)

## Context
Prior attempts (`migration/carddemo-java`, `migration/ts`) made stack and convention choices ticket by ticket; later
tickets contradicted earlier ones (id serialisation, timestamp formats, rounding; see `prior-work-lessons.md`). The
plan runs many tickets in parallel against `migrations/carddemo-java-2`.

## Decision
Record each architecture decision as an ADR under `docs/adr/`, summarised in `docs/migration/architecture.md`.
A ticket that needs a different choice adds a superseding ADR in its own PR. CI checks the index and sections.

## Consequences
Reviewers check code against the ADRs. Customer reference architectures, when supplied, replace the defaults by
superseding ADRs rather than edits.
