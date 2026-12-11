package com.carddemo.batch.intcalc.domain;

import java.math.BigDecimal;

/** TRAN-CAT-BAL-RECORD (copybook CVTRA01Y, RECLN 50). Key: acct-id + tran-type-cd + tran-cat-cd. */
public record TranCatBalance(long acctId, String tranTypeCd, int tranCatCd, BigDecimal balance) {
}
