package com.carddemo.common.security;

import com.carddemo.common.traceability.NoCobolSource;

/** The verified caller of an internal request (ADR-0008 / architecture §10). */
@NoCobolSource(reason = "ADR-0008 / architecture §10: verified service caller")
public record ServicePrincipal(String clientId, String identity, String jobName, Long jobExecutionId) {

    public static final String REQUEST_ATTRIBUTE = ServicePrincipal.class.getName();
}
