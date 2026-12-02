package com.carddemo.batch.framework;

import com.carddemo.common.traceability.CobolSource;

/**
 * {@code CALL 'CEE3ABD' USING ABCODE, TIMING}: ends the step and the job with an abend code. The job fails, its process
 * exit code is {@value ReturnCode#ABEND}, and the abend code, program and paragraph are logged (ADR-0007).
 * Any other uncaught exception is reported as {@code U4038}, LE's abend for an unhandled condition.
 */
@CobolSource(program = "CBTRN02C", paragraph = "9999-ABEND-PROGRAM")
@CobolSource(program = "CBACT04C", paragraph = "9999-ABEND-PROGRAM")
@CobolSource(program = "CBTRN03C", paragraph = "9999-ABEND-PROGRAM")
public class BatchAbendException extends RuntimeException {

    /** LE abend code for an unhandled condition. */
    public static final int UNHANDLED_CONDITION = 4038;

    private final int abendCode;
    private final String program;
    private final String paragraph;

    public BatchAbendException(int abendCode, String program, String paragraph, String message, Throwable cause) {
        super(String.format("U%04d %s %s%s", abendCode, program, paragraph, message == null ? "" : ": " + message),
                cause);
        if (abendCode < 0 || abendCode > 4095) {
            throw new IllegalArgumentException("abend code must be 0..4095: " + abendCode);
        }
        this.abendCode = abendCode;
        this.program = program;
        this.paragraph = paragraph;
    }

    /** {@code MOVE abcode TO ABCODE; CALL 'CEE3ABD'} from {@code program} {@code paragraph}. */
    @CobolSource(program = "CBTRN02C", paragraph = "9999-ABEND-PROGRAM")
    public static BatchAbendException cee3abd(int abcode, String program, String paragraph) {
        return new BatchAbendException(abcode, program, paragraph, null, null);
    }

    @CobolSource(program = "CBTRN02C", paragraph = "9999-ABEND-PROGRAM")
    public static BatchAbendException cee3abd(int abcode, String program, String paragraph, String message) {
        return new BatchAbendException(abcode, program, paragraph, message, null);
    }

    public int abendCode() {
        return abendCode;
    }

    /** The user abend code as the console shows it, e.g. {@code U0999}. */
    public String abendCodeText() {
        return String.format("U%04d", abendCode);
    }

    public String program() {
        return program;
    }

    public String paragraph() {
        return paragraph;
    }

    /**
     * The abend a failure stands for: the first {@code BatchAbendException} in its cause chain, else U4038 with no
     * program or paragraph ({@code -}).
     */
    public static BatchAbendException of(Throwable failure, String stepName) {
        for (Throwable t = failure; t != null; t = t.getCause()) {
            if (t instanceof BatchAbendException abend) {
                return abend;
            }
            if (t.getCause() == t) {
                break;
            }
        }
        return new BatchAbendException(UNHANDLED_CONDITION, "-", "-", "unhandled condition in " + stepName
                + (failure == null ? "" : ": " + failure.getClass().getSimpleName() + ": " + failure.getMessage()),
                failure);
    }
}
