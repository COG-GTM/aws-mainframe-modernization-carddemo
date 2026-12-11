package com.carddemo.batch.intcalc.record;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.math.RoundingMode;

/**
 * Encoding helpers for COBOL DISPLAY fields as they appear in the CardDemo ASCII data files
 * ({@code app/data/ASCII}): PIC X is space padded on the right, PIC 9 is zero padded on the left and
 * PIC S9 is zoned decimal with the sign overpunched on the last digit ('{', 'A'-'I' positive;
 * '}', 'J'-'R' negative).
 */
public final class CobolFields {

    private static final String POSITIVE_OVERPUNCH = "{ABCDEFGHI";
    private static final String NEGATIVE_OVERPUNCH = "}JKLMNOPQR";

    private CobolFields() {
    }

    public static String alnum(String value, int length) {
        String v = value == null ? "" : value;
        if (v.length() >= length) {
            return v.substring(0, length);
        }
        return v + " ".repeat(length - v.length());
    }

    /** MOVE of an integer to PIC 9(n): high-order digits beyond n are truncated. */
    public static String unsigned(long value, int digits) {
        String s = BigInteger.valueOf(Math.abs(value)).mod(BigInteger.TEN.pow(digits)).toString();
        return "0".repeat(digits - s.length()) + s;
    }

    public static long parseUnsigned(String field) {
        String trimmed = field.trim();
        return trimmed.isEmpty() ? 0L : Long.parseLong(trimmed);
    }

    /** Encodes a PIC S9(intDigits)V9(scale) zoned decimal field (trailing overpunched sign). */
    public static String signed(BigDecimal value, int intDigits, int scale) {
        BigDecimal truncated = truncate(value, intDigits, scale);
        String digits = truncated.abs().movePointRight(scale).toBigIntegerExact().toString();
        int width = intDigits + scale;
        digits = "0".repeat(width - digits.length()) + digits;
        int last = digits.charAt(width - 1) - '0';
        char sign = truncated.signum() < 0 ? NEGATIVE_OVERPUNCH.charAt(last) : POSITIVE_OVERPUNCH.charAt(last);
        return digits.substring(0, width - 1) + sign;
    }

    /** Decodes a zoned decimal field. A plain trailing digit is read as positive. */
    public static BigDecimal parseSigned(String field, int scale) {
        char lastChar = field.charAt(field.length() - 1);
        int digit;
        boolean negative = false;
        if (Character.isDigit(lastChar)) {
            digit = lastChar - '0';
        } else if (POSITIVE_OVERPUNCH.indexOf(lastChar) >= 0) {
            digit = POSITIVE_OVERPUNCH.indexOf(lastChar);
        } else if (NEGATIVE_OVERPUNCH.indexOf(lastChar) >= 0) {
            digit = NEGATIVE_OVERPUNCH.indexOf(lastChar);
            negative = true;
        } else {
            throw new NumberFormatException("Invalid zoned decimal sign in '" + field + "'");
        }
        String body = field.substring(0, field.length() - 1).replace(' ', '0');
        BigDecimal unscaled = new BigDecimal(new BigInteger(body + digit));
        BigDecimal value = unscaled.movePointLeft(scale);
        return negative ? value.negate() : value;
    }

    /**
     * Stores {@code value} into a PIC S9(intDigits)V9(scale) receiver the way COBOL does without
     * ROUNDED / ON SIZE ERROR: excess decimals and excess high-order integer digits are dropped.
     */
    public static BigDecimal truncate(BigDecimal value, int intDigits, int scale) {
        BigDecimal scaled = value.setScale(scale, RoundingMode.DOWN);
        BigInteger modulus = BigInteger.TEN.pow(intDigits + scale);
        BigInteger unscaled = scaled.unscaledValue();
        BigInteger kept = unscaled.abs().mod(modulus);
        return new BigDecimal(unscaled.signum() < 0 ? kept.negate() : kept, scale);
    }
}
