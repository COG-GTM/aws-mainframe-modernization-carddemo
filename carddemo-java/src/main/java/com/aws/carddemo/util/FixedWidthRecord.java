package com.aws.carddemo.util;

import java.math.BigDecimal;

/**
 * Cursor over one fixed-width record laid out by a COBOL copybook. Handles USAGE DISPLAY
 * alphanumerics, unsigned numerics and signed zoned decimals with a trailing overpunch sign
 * (e.g. {@code 0000005047G} = +504.77 for PIC S9(09)V99).
 */
public final class FixedWidthRecord {

    private final String data;
    private int pos;

    public FixedWidthRecord(String data, int recordLength) {
        String d = data == null ? "" : data;
        if (d.length() < recordLength) {
            d = d + " ".repeat(recordLength - d.length());
        }
        this.data = d;
    }

    /** PIC X(n), right-trimmed. */
    public String text(int length) {
        return CobolText.rtrim(raw(length));
    }

    /** PIC 9(n) unsigned display numeric. */
    public long number(int length) {
        String s = raw(length).trim();
        return s.isEmpty() ? 0L : Long.parseLong(s);
    }

    /** PIC S9(i)V9(s) signed zoned decimal (or unsigned when no overpunch is present). */
    public BigDecimal decimal(int integerDigits, int scale) {
        return ZonedDecimal.parse(raw(integerDigits + scale), scale);
    }

    public FixedWidthRecord skip(int length) {
        pos += length;
        return this;
    }

    private String raw(int length) {
        String s = data.substring(pos, Math.min(pos + length, data.length()));
        pos += length;
        return s;
    }
}
