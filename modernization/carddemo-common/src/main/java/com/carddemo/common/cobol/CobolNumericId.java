package com.carddemo.common.cobol;

import com.carddemo.common.traceability.CobolSource;
import java.util.Locale;

/**
 * {@code PIC 9(n)} keys: stored as numbers, serialized zero-padded to n digits, range-checked at the edge (L3).
 */
@CobolSource(program = "COACTUPC", paragraph = "1210-EDIT-ACCOUNT", note = "ACCT-ID 9(11) must be numeric and non-zero")
public final class CobolNumericId {

    private CobolNumericId() {
    }

    public static long max(int digits) {
        if (digits < 1 || digits > 18) {
            throw new IllegalArgumentException("digits must be 1..18");
        }
        return (long) Math.pow(10, digits) - 1;
    }

    public static String format(long id, int digits) {
        if (id < 0 || id > max(digits)) {
            throw new IllegalArgumentException(id + " is outside PIC 9(" + digits + ")");
        }
        return String.format(Locale.ROOT, "%0" + digits + "d", id);
    }

    /** Parses up to n ASCII digits; anything else (sign, blanks, too long) is rejected. */
    @CobolSource(program = "COACTUPC", paragraph = "1210-EDIT-ACCOUNT")
    public static long parse(String text, int digits) {
        if (text == null || text.isEmpty() || text.length() > digits || !text.chars().allMatch(c -> c >= '0' && c <= '9')) {
            throw new IllegalArgumentException("not a PIC 9(" + digits + ") value");
        }
        return Long.parseLong(text);
    }
}
