package com.carddemo.common.security;

import com.carddemo.common.traceability.NoCobolSource;
import java.util.OptionalLong;

/**
 * Which identity an outgoing internal call asks for (ADR-0008 / architecture §10). Only batch-service supplies a job
 * execution id, and only while a job runs; every other caller uses its own client id (L37).
 */
@FunctionalInterface
@NoCobolSource(reason = "ADR-0008 / architecture §10: caller identity of outgoing internal calls")
public interface ServiceCallerIdentity {

    ServiceCallerIdentity SERVICE = OptionalLong::empty;

    /** The running batch job execution, when the call is made from one. */
    OptionalLong batchJobExecution();
}
