package com.carddemo.batch.intcalc;

import com.carddemo.common.traceability.CobolSource;
import java.math.BigDecimal;

/**
 * CBACT04C {@code 1050-UPDATE-ACCOUNT} as a call to the account owner (ADR-0004, architecture.md §5.2): add the
 * account's total interest to ACCT-CURR-BAL and zero both cycle totals, once per (account, PARM-DATE month). Returns
 * the cycle's stored total interest: the amount just applied, or the one an earlier execution applied (a replay).
 */
@CobolSource(program = "CBACT04C", paragraph = "1050-UPDATE-ACCOUNT")
public interface AccountInterestCycles {

    @CobolSource(program = "CBACT04C", paragraph = "1050-UPDATE-ACCOUNT",
            note = "ADD WS-TOTAL-INT TO ACCT-CURR-BAL, MOVE 0 TO both cycle totals, REWRITE FD-ACCTFILE-REC")
    BigDecimal apply(long acctId, String parmDate, BigDecimal totalInterest);
}
