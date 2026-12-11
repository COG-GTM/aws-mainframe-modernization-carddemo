package com.carddemo.batch.intcalc.job;

import com.carddemo.batch.intcalc.record.CobolFields;
import java.math.BigDecimal;
import java.math.RoundingMode;

/** Paragraph 1300-COMPUTE-INTEREST arithmetic. */
public final class InterestCalculator {

    private static final BigDecimal MONTHS_TIMES_PERCENT = BigDecimal.valueOf(1200);

    private InterestCalculator() {
    }

    /**
     * {@code COMPUTE WS-MONTHLY-INT = (TRAN-CAT-BAL * DIS-INT-RATE) / 1200}. No ROUNDED clause, so the
     * quotient is truncated toward zero to the 2 decimals of WS-MONTHLY-INT (PIC S9(09)V99), and
     * high-order digits beyond 9 are dropped (no ON SIZE ERROR).
     */
    public static BigDecimal monthlyInterest(BigDecimal tranCatBal, BigDecimal disIntRate) {
        BigDecimal quotient = tranCatBal.multiply(disIntRate).divide(MONTHS_TIMES_PERCENT, 2, RoundingMode.DOWN);
        return CobolFields.truncate(quotient, 9, 2);
    }
}
