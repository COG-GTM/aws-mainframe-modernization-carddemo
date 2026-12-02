package com.carddemo.common.cobol.record;

import com.carddemo.common.traceability.NoCobolSource;

/** A field's bytes or value do not fit its copybook picture. */
@NoCobolSource(reason = "Codec error type")
public class CobolDataException extends RuntimeException {

    private final String field;

    public CobolDataException(String record, String field, int offset, String detail, Throwable cause) {
        super(record + "." + field + " at offset " + offset + ": " + detail, cause);
        this.field = field;
    }

    public String field() {
        return field;
    }
}
