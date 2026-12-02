package com.carddemo.batch.utility;

import com.carddemo.batch.framework.JclJobListener;
import com.carddemo.common.traceability.NoCobolSource;
import java.time.LocalDateTime;
import org.springframework.batch.core.step.StepExecution;

/**
 * {@code ACCEPT ... FROM DATE/TIME} and {@code FUNCTION CURRENT-DATE} for the s4.6 jobs: the job parameter
 * {@code CURRENT-DATE} (ISO local date-time, e.g. {@code 2022-07-18T00:00}, the golden set's frozen clock) if given,
 * otherwise the run timestamp {@link JclJobListener} froze for the job instance.
 */
@NoCobolSource(reason = "Clock of a batch run")
public final class CobolClock {

    public static final String PARAMETER = "CURRENT-DATE";

    private CobolClock() {
    }

    public static LocalDateTime now(StepExecution step) {
        String fixed = step.getJobParameters().getString(PARAMETER);
        if (fixed != null) {
            return LocalDateTime.parse(fixed);
        }
        String frozen = step.getJobExecution().getExecutionContext().getString(JclJobListener.RUN_TIMESTAMP, null);
        return frozen != null ? LocalDateTime.parse(frozen) : LocalDateTime.now();
    }
}
