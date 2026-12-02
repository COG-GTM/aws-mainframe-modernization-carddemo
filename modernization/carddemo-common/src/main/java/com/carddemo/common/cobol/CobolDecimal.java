package com.carddemo.common.cobol;

import com.carddemo.common.traceability.CobolSource;
import java.math.BigDecimal;
import java.math.RoundingMode;

/**
 * Stores into a numeric picture such as {@code S9(10)V99}: truncate toward zero to the picture's scale, never round
 * (L1; no {@code ROUNDED} in app/cbl), and reject values with more integer digits than the picture (L2).
 */
@CobolSource(program = "CBACT04C", paragraph = "1300-COMPUTE-INTEREST", note = "COMPUTE into V99 truncates")
public final class CobolDecimal {

    private CobolDecimal() {
    }

    @CobolSource(program = "CBACT04C", paragraph = "1300-COMPUTE-INTEREST")
    public static BigDecimal truncate(BigDecimal value, int scale) {
        return value.setScale(scale, RoundingMode.DOWN);
    }

    public static boolean fits(BigDecimal value, int integerDigits, int scale) {
        BigDecimal truncated = truncate(value, scale);
        return truncated.precision() - truncated.scale() <= integerDigits;
    }

    /** Truncates to {@code scale}; throws {@link ArithmeticException} when the integer part overflows the picture. */
    @CobolSource(program = "CBTRN02C", paragraph = "2800-UPDATE-ACCOUNT-REC", note = "ADD into ACCT-CURR-BAL S9(10)V99")
    public static BigDecimal store(BigDecimal value, int integerDigits, int scale) {
        if (!fits(value, integerDigits, scale)) {
            throw new ArithmeticException(value.toPlainString() + " does not fit S9(" + integerDigits + ")V9(" + scale + ")");
        }
        return truncate(value, scale);
    }
}
