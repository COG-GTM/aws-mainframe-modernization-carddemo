package com.carddemo.dataloader;

import com.carddemo.common.cobol.record.DecodedRecord;
import com.carddemo.common.traceability.NoCobolSource;
import java.math.BigDecimal;
import java.time.LocalDate;
import java.time.format.DateTimeFormatter;
import java.time.format.DateTimeParseException;
import java.time.format.ResolverStyle;

/** Rules K, T, N, M and D of {@code docs/migration/copybook-to-schema.md} §2, applied to one decoded field. */
@NoCobolSource(reason = "copybook-to-schema conversion rules")
final class FieldRules {

    private static final DateTimeFormatter ISO_DATE =
            DateTimeFormatter.ofPattern("uuuu-MM-dd").withResolverStyle(ResolverStyle.STRICT);

    private FieldRules() {
    }

    /** Rule K: trailing spaces trimmed, never NULL. A key cannot hold LOW-VALUES. */
    static String key(String value, String field) {
        if (value.indexOf('\0') >= 0) {
            throw new LoadException("key field " + field + " contains LOW-VALUES");
        }
        return value.stripTrailing();
    }

    /** Rule T: trailing spaces trimmed; all spaces or all LOW-VALUES become NULL; an embedded x'00' fails. */
    static String text(String value, String field) {
        if (value.chars().allMatch(c -> c == ' ') || value.chars().allMatch(c -> c == 0)) {
            return null;
        }
        if (value.indexOf('\0') >= 0) {
            throw new LoadException("field " + field + " contains LOW-VALUES");
        }
        return value.stripTrailing();
    }

    /** Rule N: unsigned DISPLAY number; the codec already rejected non-numeric bytes. */
    static long number(DecodedRecord record, String field) {
        return record.getDecimal(field).longValueExact();
    }

    /** Rule M: signed money, scale 2 exactly as decoded (negative zero becomes 0). */
    static BigDecimal money(DecodedRecord record, String field) {
        BigDecimal value = record.getDecimal(field).setScale(2);
        return value.signum() == 0 ? BigDecimal.ZERO.setScale(2) : value;
    }

    private static final java.util.Set<String> ZERO_DATES = java.util.Set.of("0000-00-00", "0000000000");

    /**
     * Rule D (decision d-card-expiry-date = date-reject): blanks, zeros or LOW-VALUES are NULL, a valid ISO date is a
     * {@link LocalDate}, anything else fails the load naming the key and the field (not the value: it may be a birth date).
     */
    static LocalDate date(String value, String field, String key) {
        if (value.isBlank() || value.chars().allMatch(c -> c == 0) || ZERO_DATES.contains(value)) {
            return null;
        }
        try {
            return LocalDate.parse(value, ISO_DATE);
        } catch (DateTimeParseException e) {
            throw new LoadException("key " + key + " field " + field
                    + ": invalid date, value withheld (rule D, d-card-expiry-date = date-reject)");
        }
    }
}
