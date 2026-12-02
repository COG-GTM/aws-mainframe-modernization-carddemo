package com.carddemo.common.cobol.record;

import com.carddemo.common.cobol.CobolText;
import com.carddemo.common.traceability.CobolSource;
import java.util.Map;
import java.util.Set;
import java.util.function.Function;

/**
 * Chooses the REDEFINES alternatives in use for one record, reading base-view fields (e.g. a record-type byte)
 * through {@code field}. The same selector serves decode (fields read from bytes) and encode (fields read from
 * the values).
 */
@FunctionalInterface
@CobolSource(program = "CBIMPORT", paragraph = "2200-PROCESS-RECORD-BY-TYPE", note = "EVALUATE EXPORT-REC-TYPE picks the REDEFINES view")
public interface ViewSelector {

    Set<String> select(Function<String, Object> field);

    static ViewSelector none() {
        return field -> Set.of();
    }

    static ViewSelector always(String... alternatives) {
        Set<String> view = Set.of(alternatives);
        return field -> view;
    }

    /** Picks the alternative mapped to the (trailing-space trimmed) value of {@code discriminator}; none if unmapped. */
    static ViewSelector byField(String discriminator, Map<String, String> alternativeByValue) {
        return field -> {
            Object value = field.apply(discriminator);
            String key = value instanceof String s ? CobolText.trimToNull(s) : String.valueOf(value);
            String alternative = key == null ? null : alternativeByValue.get(key);
            return alternative == null ? Set.of() : Set.of(alternative);
        };
    }
}
