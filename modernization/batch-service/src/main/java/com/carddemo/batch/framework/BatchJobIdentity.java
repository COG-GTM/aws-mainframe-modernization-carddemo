package com.carddemo.batch.framework;

import com.carddemo.common.security.ServiceCallerIdentity;
import com.carddemo.common.traceability.NoCobolSource;
import java.util.ArrayDeque;
import java.util.Deque;
import java.util.Optional;
import org.springframework.stereotype.Component;

/**
 * The {@code BATCH} identity for internal calls, present only on the thread of a running job execution
 * (ADR-0008 / architecture §10, L37): {@link JclJobListener} enters it before the job and leaves it after. Calls made
 * outside a job execution ask for the plain {@code batch-service} identity.
 */
@Component
@NoCobolSource(reason = "ADR-0008 / architecture §10: only batch-service job executions get the BATCH identity (L37)")
public class BatchJobIdentity implements ServiceCallerIdentity {

    /** Innermost first: a job a chain step launches runs inside its chain's job and hands it back on return. */
    private static final ThreadLocal<Deque<BatchJob>> RUNNING = ThreadLocal.withInitial(ArrayDeque::new);

    static void enter(String jobName, long jobExecutionId) {
        RUNNING.get().push(new BatchJob(jobName, jobExecutionId));
    }

    static void leave() {
        Deque<BatchJob> running = RUNNING.get();
        running.poll();
        if (running.isEmpty()) {
            RUNNING.remove();
        }
    }

    @Override
    public Optional<BatchJob> batchJob() {
        return Optional.ofNullable(RUNNING.get().peek());
    }
}
