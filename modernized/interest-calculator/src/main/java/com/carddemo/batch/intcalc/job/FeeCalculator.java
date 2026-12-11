package com.carddemo.batch.intcalc.job;

import com.carddemo.batch.intcalc.domain.Account;
import com.carddemo.batch.intcalc.domain.DisclosureGroup;
import com.carddemo.batch.intcalc.domain.TranCatBalance;

/**
 * Extension point for paragraph 1400-COMPUTE-FEES, which is an empty stub in CBACT04C. Called
 * after interest is computed, only for category balances whose disclosure-group rate is non-zero.
 */
@FunctionalInterface
public interface FeeCalculator {

    FeeCalculator NO_OP = (balance, account, group) -> { };

    void computeFees(TranCatBalance balance, Account account, DisclosureGroup group);
}
