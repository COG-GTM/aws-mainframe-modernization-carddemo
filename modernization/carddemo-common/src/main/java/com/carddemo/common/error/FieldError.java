package com.carddemo.common.error;

import com.carddemo.common.traceability.CobolSource;

/** One field edit failure; {@code field} is the input React focuses, as {@code MOVE -1 TO <field>L} did. */
@CobolSource(program = "COTRN02C", paragraph = "VALIDATE-INPUT-DATA-FIELDS", note = "cursor positioning on the failing field")
public record FieldError(String field, String message) {
}
