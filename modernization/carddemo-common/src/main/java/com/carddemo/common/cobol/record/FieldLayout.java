package com.carddemo.common.cobol.record;

import com.carddemo.common.cobol.Picture;
import com.carddemo.common.traceability.NoCobolSource;

/**
 * One elementary field occurrence at its absolute offset in the record. {@code key} is the name plus subscripts
 * ({@code EXP-CUST-ADDR-LINE(2)}); FILLER is keyed {@code FILLER@offset}; a name repeated in the same view is
 * qualified {@code NAME OF PARENT}.
 */
@NoCobolSource(reason = "Flattened field occurrence (compiler semantics)")
public record FieldLayout(String key, String name, int offset, int length, Picture picture, Usage usage) {

    public boolean isFiller() {
        return "FILLER".equals(name);
    }
}
