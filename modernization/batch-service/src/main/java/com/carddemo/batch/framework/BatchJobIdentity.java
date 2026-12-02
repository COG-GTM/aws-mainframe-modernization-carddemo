package com.carddemo.batch.framework;

import com.carddemo.common.security.ServiceCallerIdentity;
import com.carddemo.common.traceability.NoCobolSource;
import java.util.OptionalLong;
import org.springframework.stereotype.Component;

/**
 * The {@code BATCH} identity for internal calls, present only on the thread of a running job execution
 * (ADR-0008 / architecture §10, L37): {@link JclJobListener} enters it before the job and leaves it after. Calls made
 * outside a job execution ask for the plain {@code batch-service} identity.
 */
@Component
@NoCobolSource(reason = "ADR-0008 / architecture §10: only batch-service job executions get the BATCH identity (L37)")
public class BatchJobIdentity implements ServiceCallerIdentity {

    private static final ThreadLocal<Long> RUNNING = new ThreadLocal<>();

    static void enter(long jobExecutionId) {
        RUNNING.set(jobExecutionId);
    }

    static void leave() {
        RUNNING.remove();
    }

    @Override
    public OptionalLong batchJobExecution() {
        Long id = RUNNING.get();
        return id == null ? OptionalLong.empty() : OptionalLong.of(id);
    }
}
