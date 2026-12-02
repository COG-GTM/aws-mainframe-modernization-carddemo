package com.carddemo.common.cobol;

import com.carddemo.common.traceability.CobolSource;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.Locale;

/**
 * Signed zoned decimal ({@code S9(n)V9(m)} DISPLAY) in the ASCII sample files: the last byte carries the sign as an
 * overpunch, {@code {A..I} = +0..+9} and {@code }J..R} = -0..-9}; plain digits are positive. In cp037 these are
 * the {@code C}/{@code D} zone bytes, so the same text form serves the EBCDIC files once decoded with {@link CodePage}.
 */
@CobolSource(program = "CBTRN02C", paragraph = "1000-DALYTRAN-GET-NEXT", note = "DALYTRAN-AMT S9(09)V99 read from DALYTRAN")
public final class ZonedDecimal {

    private static final String POSITIVE = "{ABCDEFGHI";
    private static final String NEGATIVE = "}JKLMNOPQR";

    private ZonedDecimal() {
    }

    public static BigDecimal decode(String field, int scale) {
        return decode(field, scale, true);
    }

    /** Unsigned {@code 9(n)} fields must be all digits; signed ones may carry an overpunch on the last byte. */
    public static BigDecimal decode(String field, int scale, boolean signed) {
        if (!signed) {
            if (field == null || field.isEmpty() || !field.chars().allMatch(c -> c >= '0' && c <= '9')) {
                throw new IllegalArgumentException("non-numeric unsigned zoned decimal '" + field + "'");
            }
            return new BigDecimal(new BigInteger(field), scale);
        }
        if (field == null || field.isEmpty()) {
            throw new IllegalArgumentException("empty zoned decimal");
        }
        char last = field.charAt(field.length() - 1);
        boolean negative;
        char digit;
        if (last >= '0' && last <= '9') {
            negative = false;
            digit = last;
        } else if (POSITIVE.indexOf(last) >= 0) {
            negative = false;
            digit = (char) ('0' + POSITIVE.indexOf(last));
        } else if (NEGATIVE.indexOf(last) >= 0) {
            negative = true;
            digit = (char) ('0' + NEGATIVE.indexOf(last));
        } else {
            throw new IllegalArgumentException("invalid sign byte '" + last + "'");
        }
        String digits = field.substring(0, field.length() - 1) + digit;
        if (!digits.chars().allMatch(c -> c >= '0' && c <= '9')) {
            throw new IllegalArgumentException("non-numeric zoned decimal '" + field + "'");
        }
        BigInteger unscaled = new BigInteger(digits);
        return new BigDecimal(negative ? unscaled.negate() : unscaled, scale);
    }

    /** Encodes into {@code digits} total digits with {@code scale} decimals, truncating extra decimals (L1). */
    public static String encode(BigDecimal value, int digits, int scale) {
        return encode(value, digits, scale, true);
    }

    /** Signed values always carry the overpunch ({@code C}/{@code D} zone); unsigned ones are plain digits. */
    public static String encode(BigDecimal value, int digits, int scale, boolean signed) {
        if (!signed) {
            BigDecimal stored = CobolDecimal.store(value, digits - scale, scale);
            if (stored.signum() < 0) {
                throw new IllegalArgumentException("negative value for an unsigned zoned field");
            }
            return String.format(Locale.ROOT, "%0" + digits + "d", stored.unscaledValue());
        }
        BigDecimal stored = CobolDecimal.store(value, digits - scale, scale);
        String text = String.format(Locale.ROOT, "%0" + digits + "d", stored.unscaledValue().abs());
        int last = text.charAt(text.length() - 1) - '0';
        char sign = stored.signum() < 0 ? NEGATIVE.charAt(last) : POSITIVE.charAt(last);
        return text.substring(0, text.length() - 1) + sign;
    }
}
