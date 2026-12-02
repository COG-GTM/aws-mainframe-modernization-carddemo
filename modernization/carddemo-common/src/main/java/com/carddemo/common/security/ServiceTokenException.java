package com.carddemo.common.security;

import com.carddemo.common.traceability.NoCobolSource;

/** A service token that is missing, invalid, expired or for another audience (ADR-0008 / architecture §10). */
@NoCobolSource(reason = "ADR-0008 / architecture §10: rejected service token")
public class ServiceTokenException extends RuntimeException {

    public ServiceTokenException(String message) {
        super(message);
    }

    public ServiceTokenException(String message, Throwable cause) {
        super(message, cause);
    }
}
