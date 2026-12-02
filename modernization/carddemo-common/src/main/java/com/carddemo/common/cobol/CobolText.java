package com.carddemo.common.cobol;

import com.carddemo.common.traceability.CobolSource;

/** {@code PIC X(n)} values: trailing-space padding on the mainframe, trimmed and all-blank → null in Java (L10). */
@CobolSource(program = "COCRDLIC", paragraph = "9500-FILTER-RECORDS", note = "SPACES / LOW-VALUES mean no filter")
public final class CobolText {

    private CobolText() {
    }

    /** Strips trailing spaces and LOW-VALUES; an all-blank field becomes null. Leading spaces are data. */
    public static String trimToNull(String field) {
        if (field == null) {
            return null;
        }
        int end = field.length();
        while (end > 0 && (field.charAt(end - 1) == ' ' || field.charAt(end - 1) == '\0')) {
            end--;
        }
        return end == 0 ? null : field.substring(0, end);
    }

    /** {@code MOVE} into {@code PIC X(n)}: left-justified, space-filled, truncated on the right. */
    public static String fixedWidth(String value, int width) {
        String text = value == null ? "" : value;
        if (text.length() >= width) {
            return text.substring(0, width);
        }
        return text + " ".repeat(width - text.length());
    }
}
