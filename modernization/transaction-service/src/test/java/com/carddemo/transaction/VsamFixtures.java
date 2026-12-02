package com.carddemo.transaction;

import com.carddemo.common.testsupport.CarddemoPaths;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.time.LocalDate;
import java.time.format.DateTimeParseException;
import java.util.List;

/**
 * Test-only decoder for the fixed-width records in {@code app/data/ASCII}, applying the load rules of
 * docs/migration/copybook-to-schema.md §1 (K, T, N, M, D) so the s3.1 schema can be exercised with real data.
 */
final class VsamFixtures {

    private VsamFixtures() {
    }

    static List<String> records(String file) {
        try {
            return Files.readAllLines(CarddemoPaths.find("app/data/ASCII/" + file), StandardCharsets.US_ASCII);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    /** Rule K: trailing spaces trimmed, never null. */
    static String key(String rec, int offset, int length) {
        return rec.substring(offset, offset + length).stripTrailing();
    }

    /** Rule T: trailing spaces trimmed, all blank becomes null. */
    static String text(String rec, int offset, int length) {
        String value = key(rec, offset, length);
        return value.isEmpty() ? null : value;
    }

    /** Rule N: unsigned DISPLAY digits. */
    static long num(String rec, int offset, int length) {
        return Long.parseLong(rec.substring(offset, offset + length));
    }

    /** Rule M: signed DISPLAY with trailing overpunch, two implied decimals. */
    static BigDecimal money(String rec, int offset, int length) {
        String raw = rec.substring(offset, offset + length);
        char last = raw.charAt(length - 1);
        int digit;
        boolean negative;
        if (last == '{' || last == '}') {
            digit = 0;
            negative = last == '}';
        } else if (last >= 'A' && last <= 'I') {
            digit = last - 'A' + 1;
            negative = false;
        } else if (last >= 'J' && last <= 'R') {
            digit = last - 'J' + 1;
            negative = true;
        } else {
            digit = last - '0';
            negative = false;
        }
        BigDecimal value = new BigDecimal(raw.substring(0, length - 1) + digit).movePointLeft(2);
        return negative ? value.negate() : value;
    }

    /** Rule D: blank, zero or LOW-VALUES dates are null; any other invalid date fails the load. */
    static LocalDate date(String rec, int offset) {
        String raw = rec.substring(offset, offset + 10);
        if (raw.isBlank() || raw.chars().allMatch(ch -> ch == '0' || ch == '-' || ch == 0)) {
            return null;
        }
        try {
            return LocalDate.parse(raw);
        } catch (DateTimeParseException e) {
            throw new IllegalArgumentException("invalid date '" + raw + "' at offset " + offset, e);
        }
    }
}
