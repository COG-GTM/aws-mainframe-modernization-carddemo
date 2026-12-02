# ADR-0007: One error envelope for RESP codes and abends

## Status
Accepted (plan step s2.1)

## Context
Programs test `RESP(WS-RESP-CD)` against `DFHRESP(NORMAL|NOTFND|DUPREC|DUPKEY|ENDFILE)` and show a message;
unexpected conditions go to `ABEND-ROUTINE` or `CEE3ABD`.

## Decision
- `carddemo-common` defines `CicsResp` and one `@RestControllerAdvice` producing the envelope in architecture.md §9:
  `status`, `code`, `message`, `program`, `paragraph`, `fieldErrors`, `traceId`.
- Mapping: NOTFND → 404, DUPREC/DUPKEY → 409, version conflict → 409 `CHANGED`, edit failure → 400 `VALIDATION`,
  sign-on failure → 401, role → 403, batch window → 503 `NOTOPEN`, `WHEN OTHER` → 500 `IOERR`, abend → 500 `ABEND`.
- 5xx are logged at ERROR with program, paragraph and traceId; the body never includes stack traces.
- Batch: abend → step `FAILED`, exit code 16; COBOL `RETURN-CODE` values are kept (CBTRN02C sets 4 when it rejects).

## Consequences
The React client has one error handler; screens show `message` in the COBOL message line and focus
`fieldErrors[0].field`.
