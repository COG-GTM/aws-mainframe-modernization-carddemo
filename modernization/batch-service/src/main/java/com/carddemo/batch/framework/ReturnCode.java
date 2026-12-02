package com.carddemo.batch.framework;

import com.carddemo.common.traceability.CobolSource;
import org.springframework.batch.core.ExitStatus;
import org.springframework.batch.core.job.JobExecution;
import org.springframework.batch.core.step.StepContribution;
import org.springframework.batch.core.step.StepExecution;

/**
 * Mainframe condition codes as process exit codes (ADR-0007, ADR-0010): a step sets its {@code RETURN-CODE}, the job
 * ends with the highest step code (MAXCC, job exit code {@code RCnnnn}), and an abend ends it with {@value #ABEND}.
 * Step exit codes stay {@code COMPLETED}/{@code FAILED} so default flow transitions work; the step's code is in its
 * exit description and {@link #of(StepExecution)}, which a {@code JobExecutionDecider} can test like JCL {@code COND=}.
 */
@CobolSource(program = "CBTRN02C", note = "MOVE 4 TO RETURN-CODE when rejects were written; MAXCC over the job's steps")
public final class ReturnCode {

    public static final int NORMAL = 0;
    public static final int WARNING = 4;
    public static final int ERROR = 8;
    public static final int SEVERE = 12;
    public static final int ABEND = 16;

    /** Step execution-context key holding the step's {@code RETURN-CODE}. */
    public static final String CONTEXT_KEY = "RETURN-CODE";
    /** Exit code of an abended step or job. */
    public static final String ABEND_EXIT_CODE = "ABEND";
    private static final String PREFIX = "RC";
    private static final int MAX = 4095;

    private ReturnCode() {
    }

    /** {@code MOVE rc TO RETURN-CODE}: the last value set is the step's condition code. */
    public static void set(StepExecution step, int rc) {
        if (rc < 0 || rc > MAX) {
            throw new IllegalArgumentException("RETURN-CODE must be 0.." + MAX + ": " + rc);
        }
        step.getExecutionContext().putInt(CONTEXT_KEY, rc);
    }

    public static void set(StepContribution contribution, int rc) {
        set(contribution.getStepExecution(), rc);
    }

    /** The step's return code; 0 when it never set one. */
    public static int of(StepExecution step) {
        return step.getExecutionContext().getInt(CONTEXT_KEY, NORMAL);
    }

    /** The exit code a job carries for a return code, e.g. {@code RC0004}; also a completed step's exit description. */
    public static String exitCode(int rc) {
        return String.format("%s%04d", PREFIX, rc);
    }

    /** The return code an exit status stands for; anything that is not {@code RCnnnn} (an abend, a stop) is 16. */
    public static int fromExitStatus(ExitStatus status) {
        String code = status.getExitCode();
        if (code.length() == PREFIX.length() + 4 && code.startsWith(PREFIX)
                && code.substring(PREFIX.length()).chars().allMatch(Character::isDigit)) {
            return Integer.parseInt(code.substring(PREFIX.length()));
        }
        return ABEND;
    }

    /**
     * The process exit status for a return code. POSIX keeps only 8 bits, so a COBOL RETURN-CODE above 255 (up to
     * 4095) exits as 255 rather than wrapping (RC 256 would otherwise look like success).
     */
    public static int processExitCode(int rc) {
        return Math.min(Math.max(rc, NORMAL), 255);
    }

    /** The job's return code: its MAXCC when it completed, 16 otherwise. */
    public static int of(JobExecution job) {
        return fromExitStatus(job.getExitStatus());
    }
}
