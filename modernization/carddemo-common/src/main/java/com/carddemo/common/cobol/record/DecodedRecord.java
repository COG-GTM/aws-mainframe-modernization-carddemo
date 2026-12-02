package com.carddemo.common.cobol.record;

import com.carddemo.common.traceability.NoCobolSource;
import java.math.BigDecimal;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * Field values of one record in one view, keyed as {@link FieldLayout#key()}: {@code String} for PIC X and edited
 * fields, {@code BigDecimal} at the picture's scale for numeric fields, {@link RawBytes} for invalid content kept
 * by lenient decoding. Money is never a floating-point value.
 */
@NoCobolSource(reason = "Decoded record value holder")
public final class DecodedRecord {

    private final String record;
    private final Set<String> view;
    private final Map<String, Object> values;

    public DecodedRecord(String record, Set<String> view, Map<String, Object> values) {
        this.record = record;
        this.view = Set.copyOf(view);
        this.values = new LinkedHashMap<>(values);
    }

    public static DecodedRecord empty(RecordLayout layout, String... view) {
        return new DecodedRecord(layout.name(), Set.of(view), Map.of());
    }

    public String record() {
        return record;
    }

    public Set<String> view() {
        return view;
    }

    public Map<String, Object> values() {
        return Collections.unmodifiableMap(values);
    }

    public Object get(String key) {
        return values.get(key);
    }

    public String getString(String key) {
        return (String) values.get(key);
    }

    public BigDecimal getDecimal(String key) {
        return (BigDecimal) values.get(key);
    }

    public long getLong(String key) {
        return getDecimal(key).longValueExact();
    }

    /** Sets a value; numbers are converted to {@code BigDecimal} ({@code double}/{@code float} are refused). */
    public DecodedRecord set(String key, Object value) {
        if (value instanceof Double || value instanceof Float) {
            throw new IllegalArgumentException("floating-point value for " + key + "; use BigDecimal");
        }
        if (value instanceof Long || value instanceof Integer || value instanceof Short) {
            value = BigDecimal.valueOf(((Number) value).longValue());
        }
        values.put(key, value);
        return this;
    }

    @Override
    public boolean equals(Object o) {
        return o instanceof DecodedRecord other && record.equals(other.record) && view.equals(other.view)
                && values.equals(other.values);
    }

    @Override
    public int hashCode() {
        return Objects.hash(record, view, values);
    }

    @Override
    public String toString() {
        return record + view + values;
    }
}
