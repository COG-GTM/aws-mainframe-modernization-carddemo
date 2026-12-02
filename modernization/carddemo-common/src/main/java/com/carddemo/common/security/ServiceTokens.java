package com.carddemo.common.security;

import com.carddemo.common.traceability.NoCobolSource;
import java.time.Duration;
import java.util.List;

/**
 * Service JWT contract (ADR-0008 / architecture §10): the JOSE {@code typ} header, issuer and claims that keep service
 * tokens on {@code /internal/v1/**} apart from end-user sign-on tokens on {@code /api/v1/**}.
 */
@NoCobolSource(reason = "ADR-0008 / architecture §10: service-to-service JWT contract")
public final class ServiceTokens {

    /** JOSE {@code typ} header of a service token; end-user tokens never carry it. */
    public static final String TYPE = "svc+jwt";
    public static final String ISSUER = "carddemo-auth-service";
    /** Caller identity: the calling service's client id, or {@link #BATCH} for a batch-service job execution. */
    public static final String IDENTITY_CLAIM = "idn";
    /** Spring Batch job name and execution id; present only on {@link #BATCH} tokens (L37), logged by receivers. */
    public static final String JOB_CLAIM = "job";
    public static final String JOB_EXECUTION_CLAIM = "jobExecutionId";
    public static final String BATCH = "BATCH";
    public static final String BATCH_CLIENT = "batch-service";
    public static final String INTERNAL_PREFIX = "/internal/v1/";
    public static final Duration MAX_TTL = Duration.ofMinutes(5);
    public static final List<String> SERVICES =
            List.of("auth-service", "account-service", "card-service", "transaction-service", BATCH_CLIENT);

    private ServiceTokens() {
    }

    public static boolean isJobName(String name) {
        return name != null && name.matches("[A-Za-z0-9_.-]{1,64}");
    }

    public static boolean isInternalPath(String path) {
        return path != null && (path.startsWith(INTERNAL_PREFIX) || path.equals("/internal/v1"));
    }
}
