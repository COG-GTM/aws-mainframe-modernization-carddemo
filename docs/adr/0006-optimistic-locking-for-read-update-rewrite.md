# ADR-0006: READ UPDATE / REWRITE becomes optimistic locking

## Status
Accepted (plan step s2.1)

## Context
COACTUPC and COCRDUPC re-read the record with `READ … UPDATE` and compare it with the copy shown on screen
(COACTUPC `9700-CHECK-CHANGE-IN-REC`, COCRDUPC `9300-CHECK-CHANGE-IN-REC`) before `REWRITE`. COUSR02C
`UPDATE-USER-SEC-FILE` rewrites without that check. The old branch only checked within one request (L18).

## Decision
Every rewritten entity (`User`, `Customer`, `Account`, `Card`, `TranCatBalance`) has a JPA `@Version` column. Every read
that feeds an edit screen (GET, or the `POST …/lookup` endpoints for accounts and cards) returns `version`; PUT/DELETE require it; a stale version gives 409 `CHANGED` with "Record changed by some one else. Please
review". Updates run in one `@Transactional` method (the `SYNCPOINT` boundary). No pessimistic locks across requests.

## Consequences
Concurrent edits are detected across screens, which also covers COUSR02C (a deliberate strengthening, logged in the
residual-risk file).
