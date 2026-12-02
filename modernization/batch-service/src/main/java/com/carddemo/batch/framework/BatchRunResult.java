package com.carddemo.batch.framework;

import com.carddemo.common.traceability.NoCobolSource;
import org.springframework.batch.core.job.JobExecution;

/** Outcome of one launch: the process exit code, the execution (null when the job did not run) and why not. */
@NoCobolSource(reason = "Launch result")
public record BatchRunResult(int returnCode, JobExecution execution, String notRunReason) {

    public static BatchRunResult ran(JobExecution execution) {
        return new BatchRunResult(ReturnCode.of(execution), execution, null);
    }

    /** The job was refused before any step ran (unknown job, bad arguments, completed instance): exit 16. */
    public static BatchRunResult notRun(String reason) {
        return new BatchRunResult(ReturnCode.ABEND, null, reason);
    }
}
