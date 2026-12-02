# Residual risks and deliberate deviations

Kept COBOL defects, deliberate behaviour changes and open decisions, as required by
[ADR-0013](../adr/0013-verification-golden-set-and-flow-tests.md). Each entry names the COBOL source, the target
behaviour and the decision.

| Id | COBOL source | Target behaviour | Kind | Decision |
|---|---|---|---|---|
| R1 | COSGN00C `PROCESS-ENTER-KEY`, COUSR01C `WRITE-USER-SEC-FILE`, COUSR02C `UPDATE-USER-INFO` | Migrated passwords stay case-insensitive (hashed upper-cased, `password_case_folded = true`). Passwords set or changed after migration are case-sensitive. Golden-set and flow tests expect a lower-case variant of a new password to fail sign-on. | Deliberate deviation | d-password-case = case-sensitive-new |
| R2 | COSGN00C `READ-USER-SEC-FILE` | Sign-on keeps the distinct user-not-found and wrong-password messages, which reveal whether a user id exists. | Open decision (s5.1) | Generic message recommended |
| R3 | COUSR02C `UPDATE-USER-SEC-FILE` | User updates get `@Version` stale-edit rejection (409 `CHANGED`, [ADR-0006](../adr/0006-optimistic-locking-for-read-update-rewrite.md)); COBOL rewrites without a conflict check. | Deliberate deviation, confirmed or reverted in s5.1 | `@Version` (recommended default) |
| R4 | COUSR02C `PROCESS-ENTER-KEY`, `UPDATE-USER-INFO` | The password field is not prefilled (only a hash is stored). A blank password keeps the current hash instead of failing with "Password can NOT be empty". | Deliberate deviation | Required by BCrypt hashing |
| R5 | CBTRN03C via `TRANREPT` (STEP05R), CORPT00C | TRANREPT writes `TRANSACT.BKUP(+1)` as the JCL does, so a report run after TRANBKP's reset becomes the BKUP(0) that COMBTRAN restores, and older rows stay only in the earlier generation. Kept for golden-set parity. | Kept COBOL defect (follow-up) | Proposed fix: TRANREPT writes its own work dataset; needs a plan decision |
