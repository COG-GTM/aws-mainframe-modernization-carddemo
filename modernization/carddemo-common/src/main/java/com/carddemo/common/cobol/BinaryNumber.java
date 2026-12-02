package com.carddemo.common.cobol;

import com.carddemo.common.traceability.CobolSource;
import java.math.BigDecimal;

/**
 * {@code COMP} / {@code BINARY} (L5): big-endian, 2, 4 or 8 bytes for 1-4, 5-9 or 10-18 digits, two's complement
 * when signed. A decoded value with more digits than the picture is rejected ({@code 9(03) COMP} holding 1000 is
 * not numeric).
 */
@CobolSource(program = "CBEXPORT", paragraph = "2200-CREATE-CUSTOMER-EXP-REC", note = "EXP-CUST-ID 9(09) COMP")
@CobolSource(program = "CBIMPORT", paragraph = "2300-PROCESS-CUSTOMER-RECORD", note = "COMP back to DISPLAY")
public final class BinaryNumber {

    private BinaryNumber() {
    }

    public static int length(int digits) {
        if (digits < 1 || digits > 18) {
            throw new IllegalArgumentException("COMP supports 1..18 digits, not " + digits);
        }
        return digits <= 4 ? 2 : digits <= 9 ? 4 : 8;
    }

    public static BigDecimal decode(byte[] bytes, int offset, int digits, int scale, boolean signed) {
        int length = length(digits);
        long value = signed ? bytes[offset] : bytes[offset] & 0xFF;
        for (int i = 1; i < length; i++) {
            value = value << 8 | (bytes[offset + i] & 0xFF);
        }
        if (!signed && value < 0) {
            throw new IllegalArgumentException("unsigned COMP value exceeds 18 digits");
        }
        if (value == Long.MIN_VALUE || Math.abs(value) > CobolNumericId.max(digits)) {
            throw new IllegalArgumentException("COMP value " + value + " has more digits than PIC 9(" + digits + ")");
        }
        return BigDecimal.valueOf(value, scale);
    }

    public static void encode(BigDecimal value, int digits, int scale, boolean signed, byte[] out, int offset) {
        BigDecimal stored = CobolDecimal.store(value, digits - scale, scale);
        if (!signed && stored.signum() < 0) {
            throw new IllegalArgumentException("negative value for an unsigned COMP field");
        }
        long unscaled = stored.unscaledValue().longValueExact();
        int length = length(digits);
        for (int i = length - 1; i >= 0; i--) {
            out[offset + i] = (byte) unscaled;
            unscaled >>= 8;
        }
    }
}
