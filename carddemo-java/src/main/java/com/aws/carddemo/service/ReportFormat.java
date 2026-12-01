package com.aws.carddemo.service;

import java.math.BigDecimal;
import java.math.RoundingMode;

/** Report editing helpers (PIC Z/9 edit masks used by the statement and report programs). */
final class ReportFormat {

    private ReportFormat() {
    }

    /** PIC Z(9).99- : 13 characters, trailing sign. */
    static String amount(BigDecimal v) {
        BigDecimal value = v == null ? BigDecimal.ZERO : v.setScale(2, RoundingMode.DOWN);
        return String.format("%12s", value.abs().toPlainString()) + (value.signum() < 0 ? "-" : " ");
    }

    /** PIC -ZZZ,ZZZ,ZZZ.ZZ : leading sign, thousands separators. */
    static String signedAmount(BigDecimal v) {
        BigDecimal value = v == null ? BigDecimal.ZERO : v.setScale(2, RoundingMode.DOWN);
        return String.format("%,16.2f", value);
    }

    static String pad(String s, int len) {
        String v = s == null ? "" : s.replaceAll("[\\r\\n\\t\\f\\u000B\\u0085\\u2028\\u2029]", " ");
        return v.length() >= len ? v.substring(0, len) : v + " ".repeat(len - v.length());
    }

    static String center(String s, int len, char fill) {
        int left = (len - s.length()) / 2;
        return String.valueOf(fill).repeat(left) + s + String.valueOf(fill).repeat(len - left - s.length());
    }

    static String html(String s) {
        return s == null ? "" : s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;");
    }
}
