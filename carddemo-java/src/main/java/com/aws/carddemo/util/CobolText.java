package com.aws.carddemo.util;

/** Helpers for PIC X / PIC 9 display semantics. */
public final class CobolText {

    private CobolText() {
    }

    public static String rtrim(String s) {
        if (s == null) {
            return null;
        }
        int end = s.length();
        while (end > 0 && (s.charAt(end - 1) == ' ' || s.charAt(end - 1) == '\0')) {
            end--;
        }
        return s.substring(0, end);
    }

    /** True for null, empty, SPACES or LOW-VALUES. */
    public static boolean isBlank(String s) {
        return s == null || s.replace('\0', ' ').isBlank();
    }

    public static boolean isNumeric(String s) {
        return s != null && !s.isEmpty() && s.chars().allMatch(Character::isDigit);
    }

    /** Equivalent of MOVE to PIC X(n): pad/truncate. */
    public static String pad(String s, int length) {
        String v = s == null ? "" : s;
        return v.length() >= length ? v.substring(0, length) : v + " ".repeat(length - v.length());
    }

    /** Equivalent of MOVE to PIC 9(n): zero-fill left / truncate high-order digits. */
    public static String zeroPad(long value, int length) {
        String v = Long.toString(Math.abs(value));
        return v.length() >= length ? v.substring(v.length() - length) : "0".repeat(length - v.length()) + v;
    }

    public static String upper(String s) {
        return s == null ? null : s.toUpperCase(java.util.Locale.ROOT);
    }
}
