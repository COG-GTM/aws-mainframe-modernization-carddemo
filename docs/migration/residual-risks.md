# Residual risks and deliberate deviations

Kept COBOL defects, deliberate behaviour changes and open decisions, as required by
[ADR-0013](../adr/0013-verification-golden-set-and-flow-tests.md). Each entry names the COBOL source, the target
behaviour and the decision.

| Id | COBOL source | Target behaviour | Kind | Decision |
|---|---|---|---|---|
| R1 | COSGN00C `PROCESS-ENTER-KEY`, COUSR01C `WRITE-USER-SEC-FILE`, COUSR02C `UPDATE-USER-INFO` | Migrated passwords stay case-insensitive (hashed upper-cased, `password_case_folded = true`). Passwords set or changed after migration are case-sensitive. Golden-set and flow tests expect a lower-case variant of a new password to fail sign-on. | Deliberate deviation | d-password-case = case-sensitive-new |
| R2 | COSGN00C `READ-USER-SEC-FILE` | Sign-on keeps the distinct user-not-found and wrong-password messages, which reveal whether a user id exists. | Open decision (s5.1) | Generic message recommended |
| R3 | COUSR02C `UPDATE-USER-SEC-FILE` | Whether user updates get `@Version` stale-edit rejection; COBOL rewrites without a conflict check. | Open decision (s5.1) | `@Version` recommended |
