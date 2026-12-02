package com.carddemo.common.security;

import com.carddemo.common.traceability.NoCobolSource;
import java.util.Optional;

/**
 * Which identity an outgoing internal call asks for (ADR-0008 / architecture §10). Only batch-service supplies a job,
 * and only while it runs; every other caller uses its own client id (L37).
 */
@FunctionalInterface
@NoCobolSource(reason = "ADR-0008 / architecture §10: caller identity of outgoing internal calls")
public interface ServiceCallerIdentity {

    ServiceCallerIdentity SERVICE = Optional::empty;

    /** A running Spring Batch job execution; its name and id go into the {@code BATCH} token. */
    @NoCobolSource(reason = "ADR-0008 / architecture §10: job execution behind a BATCH token")
    record BatchJob(String name, long executionId) {
    }

    /** The running batch job execution, when the call is made from one. */
    Optional<BatchJob> batchJob();
}
