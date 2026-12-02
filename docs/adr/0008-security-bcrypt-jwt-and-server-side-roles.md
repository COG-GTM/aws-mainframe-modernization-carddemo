# ADR-0008: BCrypt passwords, JWT sign-on, server-side roles

## Status
Accepted (plan step s2.1)

## Context
USRSEC stores `SEC-USR-PWD PIC X(08)` in clear text; COSGN00C compares it after upper-casing. Roles are
`SEC-USR-TYPE` A/U. The old branch shipped open endpoints, a default token secret and non-revocable tokens (L35–L38).

## Decision
- Hash with BCrypt (cost 12); plaintext is never stored, logged or committed. Migrated USRSEC passwords are hashed
  upper-cased with `password_case_folded = true`, so existing sign-ons behave as in COSGN00C `PROCESS-ENTER-KEY`.
  Passwords set or changed after migration are hashed as typed with the flag `false`, and sign-on upper-cases input
  only for flagged rows (decision d-password-case). Re-hash only when the submitted password does not verify against
  the stored hash in the row's mode (L33).
- Sign-on (`POST /api/v1/auth/signon`) issues an RS256 JWT: `sub`, `typ` (A/U), `tv` (token version), 30-minute expiry.
  Public key at `/.well-known/jwks.json`; services verify with Spring Security's resource server.
- Roles: `ROLE_ADMIN` ⊃ `ROLE_USER`, enforced with `@PreAuthorize` on the server. Admin operations re-read the
  caller's row (type, `token_version`); changing type, password or deleting a user bumps `token_version`.
- Every service also checks `tv` on every request against auth-service's token-version endpoint (cache ≤ 30 s), so
  revoked tokens fail on ordinary endpoints too, not only admin ones.
- Internal APIs need a service JWT (client credentials from env); only batch job executions carry `BATCH`.
- Keys and DB credentials come from env; non-`local` profiles fail start-up without them. Compose binds 127.0.0.1.

## Consequences
Sign-on messages stay as in COSGN00C (user-not-found and wrong-password differ); that user-enumeration exposure is
logged as a residual risk for a keep/fix decision. Case-sensitive new passwords are a deliberate deviation, logged in
[residual-risks.md](../migration/residual-risks.md).
