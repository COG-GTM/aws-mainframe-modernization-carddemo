package com.carddemo.common.cobol;

import com.carddemo.common.traceability.CobolSource;
import java.math.BigDecimal;
import java.math.BigInteger;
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
        if (value.precision() - value.scale() > integerDigits) {
            return false;
        }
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

    /** {@code COMPUTE ... ROUNDED}: nearest, half away from zero (COBOL's default rounding). */
    public static BigDecimal round(BigDecimal value, int scale) {
        return value.setScale(scale, RoundingMode.HALF_UP);
    }

    /**
     * {@code MOVE} / {@code COMPUTE} with no {@code ON SIZE ERROR} into a smaller field: extra decimals truncate,
     * high-order integer digits are dropped, and an unsigned target drops the sign.
     */
    @CobolSource(program = "COBIL00C", paragraph = "PROCESS-ENTER-KEY", note = "MOVE ACCT-CURR-BAL S9(10)V99 TO TRAN-AMT S9(09)V99")
    public static BigDecimal move(BigDecimal value, int integerDigits, int scale, boolean signed) {
        BigDecimal truncated = truncate(value, scale);
        BigInteger unscaled = truncated.unscaledValue().abs().mod(BigInteger.TEN.pow(integerDigits + scale));
        if (signed && truncated.signum() < 0) {
            unscaled = unscaled.negate();
        }
        return new BigDecimal(unscaled, scale);
    }

    public static BigDecimal move(BigDecimal value, Picture target) {
        requireNumeric(target);
        return move(value, target.integerDigits(), target.scale(), target.signed());
    }

    /** {@code COMPUTE target [ROUNDED] = value} without {@code ON SIZE ERROR}. */
    public static BigDecimal compute(BigDecimal value, Picture target, boolean rounded) {
        requireNumeric(target);
        return move(rounded ? round(value, target.scale()) : value, target);
    }

    private static void requireNumeric(Picture target) {
        if (!target.isNumeric()) {
            throw new IllegalArgumentException("PIC " + target.source() + " is not numeric");
        }
    }
}
