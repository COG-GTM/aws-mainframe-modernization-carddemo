package com.carddemo.batch.cbimport;

import com.carddemo.common.cobol.BinaryNumber;
import com.carddemo.common.cobol.PackedDecimal;
import com.carddemo.common.cobol.ZonedDecimal;
import com.carddemo.common.traceability.CobolSource;
import java.math.BigDecimal;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;

/**
 * CBIMPORT's moves from a CVEXPORT {@code EXPORT-RECORD} (data at offset 40) into the output record areas. Each area
 * starts as {@code INITIALIZE} leaves it: named alphanumeric fields spaces, numeric fields zeros, and FILLER untouched,
 * which in the FD record area is binary zeros (L9). As in the COBOL, {@code ACCT-ACTIVE-STATUS} and
 * {@code CARD-ACTIVE-STATUS} are not moved and stay spaces.
 */
@CobolSource(program = "CBIMPORT")
public final class ImportRecords {

    static final int DATA = 40;

    private ImportRecords() {
    }

    @CobolSource(program = "CBIMPORT", paragraph = "2300-PROCESS-CUSTOMER-RECORD")
    public static byte[] customer(byte[] exp) {
        byte[] out = new byte[500];
        unsigned(binary(exp, DATA, 9), 9, out, 0);
        copy(exp, DATA + 4, out, 9, 225);
        copy(exp, DATA + 229, out, 234, 45);
        copy(exp, DATA + 274, out, 279, 9);
        copy(exp, DATA + 283, out, 288, 41);
        unsigned(PackedDecimal.decode(exp, DATA + 324, 3, 0, false), 3, out, 329);
        return out;
    }

    @CobolSource(program = "CBIMPORT", paragraph = "2400-PROCESS-ACCOUNT-RECORD")
    public static byte[] account(byte[] exp) {
        byte[] out = new byte[300];
        copy(exp, DATA, out, 0, 11);
        out[11] = exp[DATA + 11];                   // MOVE EXP-ACCT-ACTIVE-STATUS
        zoned(PackedDecimal.decode(exp, DATA + 12, 12, 2, true), out, 12);
        zoned(ZonedDecimal.decode(text(exp, DATA + 19, 12), 2, true), out, 24);
        zoned(PackedDecimal.decode(exp, DATA + 31, 12, 2, true), out, 36);
        copy(exp, DATA + 38, out, 48, 30);
        zoned(ZonedDecimal.decode(text(exp, DATA + 68, 12), 2, true), out, 78);
        zoned(BinaryNumber.decode(exp, DATA + 80, 12, 2, true), out, 90);
        copy(exp, DATA + 88, out, 102, 20);
        return out;
    }

    @CobolSource(program = "CBIMPORT", paragraph = "2500-PROCESS-XREF-RECORD")
    public static byte[] xref(byte[] exp) {
        byte[] out = new byte[50];
        copy(exp, DATA, out, 0, 25);
        unsigned(binary(exp, DATA + 25, 11), 11, out, 25);
        return out;
    }

    @CobolSource(program = "CBIMPORT", paragraph = "2600-PROCESS-TRAN-RECORD")
    public static byte[] transaction(byte[] exp) {
        byte[] out = new byte[350];
        copy(exp, DATA, out, 0, 132);
        String amount = ZonedDecimal.encode(PackedDecimal.decode(exp, DATA + 132, 11, 2, true), 11, 2, true);
        System.arraycopy(amount.getBytes(StandardCharsets.ISO_8859_1), 0, out, 132, 11);
        unsigned(binary(exp, DATA + 138, 9), 9, out, 143);
        copy(exp, DATA + 142, out, 152, 178);
        return out;
    }

    @CobolSource(program = "CBIMPORT", paragraph = "2650-PROCESS-CARD-RECORD")
    public static byte[] card(byte[] exp) {
        byte[] out = new byte[150];
        copy(exp, DATA, out, 0, 16);
        unsigned(binary(exp, DATA + 16, 11), 11, out, 16);
        // CARD-CVV-CD: d-cvv-storage = drop-cvv, nothing Java writes carries a verification code
        System.arraycopy("000".getBytes(StandardCharsets.ISO_8859_1), 0, out, 27, 3);
        copy(exp, DATA + 26, out, 30, 60);
        out[90] = exp[DATA + 86];                   // MOVE EXP-CARD-ACTIVE-STATUS
        return out;
    }

    /** {@code EXPORT-SEQUENCE-NUM 9(9) COMP}. */
    public static long sequence(byte[] exp) {
        return binary(exp, 27, 9).longValueExact();
    }

    private static BigDecimal binary(byte[] exp, int offset, int digits) {
        return BinaryNumber.decode(exp, offset, digits, 0, false);
    }

    private static String text(byte[] record, int offset, int length) {
        return new String(record, offset, length, StandardCharsets.ISO_8859_1);
    }

    private static void copy(byte[] from, int offset, byte[] to, int at, int length) {
        System.arraycopy(from, offset, to, at, length);
    }

    /** MOVE to {@code 9(n)} display: high-order digits beyond the picture are dropped (L2). */
    static void unsigned(BigDecimal value, int digits, byte[] out, int at) {
        BigInteger kept = value.toBigInteger().abs().mod(BigInteger.TEN.pow(digits));
        byte[] text = String.format("%0" + digits + "d", kept).getBytes(StandardCharsets.ISO_8859_1);
        System.arraycopy(text, 0, out, at, digits);
    }

    private static void zoned(BigDecimal value, byte[] out, int at) {
        byte[] text = ZonedDecimal.encode(value, 12, 2, true).getBytes(StandardCharsets.ISO_8859_1);
        System.arraycopy(text, 0, out, at, 12);
    }

    static byte[] spaces(int length) {
        byte[] out = new byte[length];
        Arrays.fill(out, (byte) ' ');
        return out;
    }
}
