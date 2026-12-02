package com.carddemo.batch.cbexport;

import com.carddemo.common.cobol.BinaryNumber;
import com.carddemo.common.cobol.PackedDecimal;
import com.carddemo.common.cobol.ZonedDecimal;
import com.carddemo.common.traceability.CobolSource;
import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.time.LocalDateTime;
import java.time.format.DateTimeFormatter;
import java.util.Arrays;

/**
 * CBEXPORT's record moves into the CVEXPORT {@code EXPORT-RECORD} (500 bytes: type, 26-byte timestamp,
 * {@code 9(9) COMP} sequence at offset 27, branch, region, 460 bytes of type-specific data at offset 40). Each record
 * starts as {@code INITIALIZE EXPORT-RECORD} leaves it (the REDEFINES are skipped, so every byte but the zero sequence
 * is a space); binary fields are big-endian and packed fields carry {@code C}/{@code D} ({@code F} unsigned).
 * Like the COBOL, the account move leaves {@code EXP-ACCT-ACTIVE-STATUS} and the card move
 * {@code EXP-CARD-ACTIVE-STATUS} as spaces: neither field is moved.
 */
@CobolSource(program = "CBEXPORT")
public final class ExportRecords {

    public static final int LENGTH = 500;
    public static final int SEQUENCE_OFFSET = 27;
    static final int DATA = 40;
    static final String BRANCH = "0001";
    static final String REGION = "NORTH";

    private ExportRecords() {
    }

    /** 1050-GENERATE-TIMESTAMP: {@code YYYY-MM-DD HH:MM:SS.00} from ACCEPT DATE YYYYMMDD / ACCEPT TIME. */
    @CobolSource(program = "CBEXPORT", paragraph = "1050-GENERATE-TIMESTAMP")
    public static String timestamp(LocalDateTime now) {
        return now.format(DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss")) + ".00";
    }

    /** The record header every 2200/3200/4200/5200/5700 paragraph moves before its data fields. */
    static byte[] header(char type, String timestamp, long sequence) {
        byte[] out = new byte[LENGTH];
        Arrays.fill(out, (byte) ' ');
        out[0] = (byte) type;
        text(timestamp, out, 1, 26);
        BinaryNumber.encode(BigDecimal.valueOf(sequence), 9, 0, false, out, SEQUENCE_OFFSET);
        text(BRANCH, out, 31, 4);
        text(REGION, out, 35, 5);
        return out;
    }

    @CobolSource(program = "CBEXPORT", paragraph = "2200-CREATE-CUSTOMER-EXP-REC")
    public static byte[] customer(byte[] cust, String timestamp, long sequence) {
        byte[] out = header('C', timestamp, sequence);
        binary(unsigned(cust, 0, 9), 9, out, DATA);
        copy(cust, 9, out, DATA + 4, 225);       // first/middle/last name, 3 address lines
        copy(cust, 234, out, DATA + 229, 45);    // state, country, zip, 2 phone numbers
        copy(cust, 279, out, DATA + 274, 9);     // CUST-SSN 9(09) -> EXP-CUST-SSN 9(09)
        copy(cust, 288, out, DATA + 283, 41);    // govt id, DOB, EFT account, primary holder
        PackedDecimal.encode(unsigned(cust, 329, 3), 3, 0, false, out, DATA + 324);
        return out;
    }

    @CobolSource(program = "CBEXPORT", paragraph = "3200-CREATE-ACCOUNT-EXP-REC")
    public static byte[] account(byte[] acct, String timestamp, long sequence) {
        byte[] out = header('A', timestamp, sequence);
        copy(acct, 0, out, DATA, 11);            // ACCT-ID 9(11)
        out[DATA + 11] = acct[11];               // ACCT-ACTIVE-STATUS
        PackedDecimal.encode(signed(acct, 12), 12, 2, true, out, DATA + 12);
        zoned(signed(acct, 24), out, DATA + 19);
        PackedDecimal.encode(signed(acct, 36), 12, 2, true, out, DATA + 31);
        copy(acct, 48, out, DATA + 38, 30);      // open, expiration, reissue dates
        zoned(signed(acct, 78), out, DATA + 68);
        BinaryNumber.encode(signed(acct, 90), 12, 2, true, out, DATA + 80);
        copy(acct, 102, out, DATA + 88, 20);     // zip, group id
        return out;
    }

    @CobolSource(program = "CBEXPORT", paragraph = "4200-CREATE-XREF-EXPORT-RECORD")
    public static byte[] xref(byte[] xref, String timestamp, long sequence) {
        byte[] out = header('X', timestamp, sequence);
        copy(xref, 0, out, DATA, 25);            // card number, XREF-CUST-ID 9(09)
        binary(unsigned(xref, 25, 11), 11, out, DATA + 25);
        return out;
    }

    @CobolSource(program = "CBEXPORT", paragraph = "5200-CREATE-TRAN-EXP-REC")
    public static byte[] transaction(byte[] tran, String timestamp, long sequence) {
        byte[] out = header('T', timestamp, sequence);
        copy(tran, 0, out, DATA, 132);           // id, type, category, source, description
        PackedDecimal.encode(signed(tran, 132, 11, 2), 11, 2, true, out, DATA + 132);
        binary(unsigned(tran, 143, 9), 9, out, DATA + 138);
        copy(tran, 152, out, DATA + 142, 178);   // merchant name/city/zip, card, orig/proc timestamps
        return out;
    }

    @CobolSource(program = "CBEXPORT", paragraph = "5700-CREATE-CARD-EXPORT-RECORD")
    public static byte[] card(byte[] card, String timestamp, long sequence) {
        byte[] out = header('D', timestamp, sequence);
        copy(card, 0, out, DATA, 16);
        binary(unsigned(card, 16, 11), 11, out, DATA + 16);
        binary(unsigned(card, 27, 3), 3, out, DATA + 24);
        copy(card, 30, out, DATA + 26, 60);      // embossed name, expiration date
        out[DATA + 86] = card[90];               // CARD-ACTIVE-STATUS
        return out;
    }

    /**
     * The record as {@code batch.work_dataset_record} keeps it: EXP-CARD-CVV-CD of a card record zeroed (d-cvv-storage
     * = drop-cvv, rule V; reviewed exception for EXPORT.DATA.PS). EXPFILE itself keeps what CBEXPORT wrote.
     */
    @CobolSource(program = "CBEXPORT", paragraph = "5700-CREATE-CARD-EXPORT-RECORD")
    public static byte[] forStorage(byte[] exp) {
        if (exp[0] != 'D') {
            return exp;
        }
        byte[] stored = exp.clone();
        java.util.Arrays.fill(stored, DATA + 24, DATA + 26, (byte) 0);
        return stored;
    }

    private static void copy(byte[] from, int offset, byte[] to, int at, int length) {
        System.arraycopy(from, offset, to, at, length);
    }

    private static void text(String value, byte[] out, int at, int length) {
        byte[] bytes = value.getBytes(StandardCharsets.ISO_8859_1);
        System.arraycopy(bytes, 0, out, at, Math.min(length, bytes.length));
    }

    static BigDecimal unsigned(byte[] record, int offset, int digits) {
        return ZonedDecimal.decode(new String(record, offset, digits, StandardCharsets.ISO_8859_1), 0, false);
    }

    /** {@code S9(10)V99} display. */
    static BigDecimal signed(byte[] record, int offset) {
        return signed(record, offset, 12, 2);
    }

    static BigDecimal signed(byte[] record, int offset, int digits, int scale) {
        return ZonedDecimal.decode(new String(record, offset, digits, StandardCharsets.ISO_8859_1), scale, true);
    }

    private static void binary(BigDecimal value, int digits, byte[] out, int at) {
        BinaryNumber.encode(value, digits, 0, false, out, at);
    }

    /** MOVE to a {@code S9(10)V99} display field: digits with the sign overpunched on the last byte. */
    private static void zoned(BigDecimal value, byte[] out, int at) {
        text(ZonedDecimal.encode(value, 12, 2, true), out, at, 12);
    }
}
