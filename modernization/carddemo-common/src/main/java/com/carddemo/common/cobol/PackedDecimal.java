package com.carddemo.common.cobol;

import com.carddemo.common.traceability.CobolSource;
import java.math.BigDecimal;
import java.math.BigInteger;

/**
 * {@code COMP-3} packed decimal (L5): two digits per byte, sign in the last nibble ({@code C/A/E/F} positive,
 * {@code D/B} negative), {@code ceil((digits + 1) / 2)} bytes. Written signs are {@code C}/{@code D} for signed
 * pictures and {@code F} for unsigned ones. Values with more digits than the picture are rejected.
 */
@CobolSource(program = "CBEXPORT", paragraph = "3200-CREATE-ACCOUNT-EXP-REC", note = "EXP-ACCT-CURR-BAL S9(10)V99 COMP-3")
@CobolSource(program = "CBIMPORT", paragraph = "2400-PROCESS-ACCOUNT-RECORD", note = "COMP-3 back to DISPLAY")
public final class PackedDecimal {

    private PackedDecimal() {
    }

    public static int length(int digits) {
        return digits / 2 + 1;
    }

    public static BigDecimal decode(byte[] bytes, int offset, int digits, int scale, boolean signed) {
        int length = length(digits);
        BigInteger unscaled = BigInteger.ZERO;
        int nibbles = length * 2 - 1;
        for (int n = 0; n < nibbles; n++) {
            int b = bytes[offset + n / 2] & 0xFF;
            int nibble = n % 2 == 0 ? b >> 4 : b & 0x0F;
            if (nibble > 9) {
                throw new IllegalArgumentException("invalid packed digit nibble " + Integer.toHexString(nibble));
            }
            if (n == 0 && nibbles > digits && nibble != 0) {
                throw new IllegalArgumentException("packed value has more digits than PIC 9(" + digits + ")");
            }
            unscaled = unscaled.multiply(BigInteger.TEN).add(BigInteger.valueOf(nibble));
        }
        int sign = bytes[offset + length - 1] & 0x0F;
        boolean negative = switch (sign) {
            case 0x0C, 0x0A, 0x0E, 0x0F -> false;
            case 0x0B, 0x0D -> true;
            default -> throw new IllegalArgumentException("invalid packed sign nibble " + Integer.toHexString(sign));
        };
        if (negative && !signed) {
            throw new IllegalArgumentException("negative sign in an unsigned packed field");
        }
        return new BigDecimal(negative ? unscaled.negate() : unscaled, scale);
    }

    /** Writes {@code value} (truncated to {@code scale}, overflow rejected) at {@code offset}. */
    public static void encode(BigDecimal value, int digits, int scale, boolean signed, byte[] out, int offset) {
        BigDecimal stored = CobolDecimal.store(value, digits - scale, scale);
        if (!signed && stored.signum() < 0) {
            throw new IllegalArgumentException("negative value for an unsigned packed field");
        }
        int length = length(digits);
        String text = stored.unscaledValue().abs().toString();
        text = "0".repeat(length * 2 - 1 - text.length()) + text;
        int sign = !signed ? 0x0F : stored.signum() < 0 ? 0x0D : 0x0C;
        for (int i = 0; i < length; i++) {
            int high = text.charAt(2 * i) - '0';
            int low = i == length - 1 ? sign : text.charAt(2 * i + 1) - '0';
            out[offset + i] = (byte) (high << 4 | low);
        }
    }
}
