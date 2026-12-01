package com.aws.carddemo.util;

import java.math.BigDecimal;

/** Conversion of COBOL signed zoned-decimal (USAGE DISPLAY, trailing overpunch) to/from BigDecimal. */
public final class ZonedDecimal {

    private static final String POSITIVE = "{ABCDEFGHI";
    private static final String NEGATIVE = "}JKLMNOPQR";

    private ZonedDecimal() {
    }

    public static BigDecimal parse(String raw, int scale) {
        String s = raw == null ? "" : raw.trim();
        if (s.isEmpty()) {
            return BigDecimal.ZERO.setScale(scale);
        }
        boolean negative = false;
        char last = s.charAt(s.length() - 1);
        int p = POSITIVE.indexOf(last);
        int n = NEGATIVE.indexOf(last);
        if (p >= 0) {
            s = s.substring(0, s.length() - 1) + p;
        } else if (n >= 0) {
            s = s.substring(0, s.length() - 1) + n;
            negative = true;
        } else if (s.startsWith("-")) {
            negative = true;
            s = s.substring(1);
        } else if (s.startsWith("+")) {
            s = s.substring(1);
        }
        BigDecimal value = new BigDecimal(s).movePointLeft(scale);
        return negative ? value.negate() : value;
    }

    /** Formats a value as PIC S9(i)V9(s) zoned decimal with trailing overpunch. */
    public static String format(BigDecimal value, int integerDigits, int scale) {
        BigDecimal v = value == null ? BigDecimal.ZERO : value;
        String digits = v.abs().setScale(scale, java.math.RoundingMode.DOWN).unscaledValue().toString();
        int width = integerDigits + scale;
        if (digits.length() > width) {
            digits = digits.substring(digits.length() - width);
        }
        digits = "0".repeat(width - digits.length()) + digits;
        int lastDigit = digits.charAt(width - 1) - '0';
        char sign = v.signum() < 0 ? NEGATIVE.charAt(lastDigit) : POSITIVE.charAt(lastDigit);
        return digits.substring(0, width - 1) + sign;
    }
}
