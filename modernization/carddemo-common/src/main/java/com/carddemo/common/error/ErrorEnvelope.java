package com.carddemo.common.error;

import com.carddemo.common.traceability.CobolSource;
import com.fasterxml.jackson.annotation.JsonInclude;
import java.util.List;

/** Body of every non-2xx response (architecture.md §9). {@code message} is the COBOL message-line text. */
@CobolSource(program = "COSGN00C", paragraph = "SEND-SIGNON-SCREEN", note = "WS-MESSAGE / ERRMSGO message line")
@JsonInclude(JsonInclude.Include.NON_NULL)
public record ErrorEnvelope(
        int status,
        String code,
        String message,
        String program,
        String paragraph,
        List<FieldError> fieldErrors,
        String traceId) {

    public ErrorEnvelope {
        fieldErrors = fieldErrors == null || fieldErrors.isEmpty() ? null : List.copyOf(fieldErrors);
    }
}
