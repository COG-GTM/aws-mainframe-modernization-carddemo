package com.carddemo.common.error;

import com.carddemo.common.traceability.CobolSource;
import java.util.List;
import org.springframework.http.HttpStatus;

/**
 * Thrown by service code for a non-NORMAL outcome; {@link CarddemoExceptionHandler} turns it into the envelope.
 * {@code program}/{@code paragraph} name the COBOL that raised the condition.
 */
@CobolSource(program = "COSGN00C", paragraph = "READ-USER-SEC-FILE", note = "non-NORMAL RESP raised to the caller")
public class CicsRespException extends RuntimeException {

    private final CicsResp resp;
    private final HttpStatus status;
    private final String program;
    private final String paragraph;
    private final List<FieldError> fieldErrors;

    public CicsRespException(CicsResp resp, String message, String program, String paragraph) {
        this(resp, resp.status(), message, program, paragraph, List.of());
    }

    public CicsRespException(CicsResp resp, HttpStatus status, String message, String program, String paragraph,
                             List<FieldError> fieldErrors) {
        super(message);
        this.resp = resp;
        this.status = status;
        this.program = program;
        this.paragraph = paragraph;
        this.fieldErrors = List.copyOf(fieldErrors);
    }

    /** Edit failure: the first error's message, every field error found so far (architecture.md §9). */
    public static CicsRespException validation(String program, String paragraph, List<FieldError> fieldErrors) {
        if (fieldErrors.isEmpty()) {
            throw new IllegalArgumentException("validation needs at least one field error");
        }
        return new CicsRespException(CicsResp.VALIDATION, CicsResp.VALIDATION.status(), fieldErrors.getFirst().message(),
                program, paragraph, fieldErrors);
    }

    /** No or expired token: 401 NOTAUTH. */
    public static CicsRespException notAuthenticated(String message) {
        return new CicsRespException(CicsResp.NOTAUTH, HttpStatus.UNAUTHORIZED, message, null, null, List.of());
    }

    public CicsResp resp() {
        return resp;
    }

    public HttpStatus status() {
        return status;
    }

    public String program() {
        return program;
    }

    public String paragraph() {
        return paragraph;
    }

    public List<FieldError> fieldErrors() {
        return fieldErrors;
    }
}
