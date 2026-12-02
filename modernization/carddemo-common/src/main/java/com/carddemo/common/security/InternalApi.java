package com.carddemo.common.security;

import com.carddemo.common.traceability.NoCobolSource;
import java.lang.annotation.Documented;
import java.lang.annotation.ElementType;
import java.lang.annotation.Retention;
import java.lang.annotation.RetentionPolicy;
import java.lang.annotation.Target;

/**
 * Marks a {@code /internal/v1/**} controller or handler and names the caller identities allowed to reach it
 * (ADR-0008 / architecture §10). Every internal handler must carry it; a service token for any other identity gets 403.
 */
@Documented
@Retention(RetentionPolicy.RUNTIME)
@Target({ElementType.TYPE, ElementType.METHOD})
@NoCobolSource(reason = "ADR-0008 / architecture §10: allowed callers of an internal endpoint")
public @interface InternalApi {

    /** Allowed identities: {@link ServiceTokens#BATCH} or a calling service's client id. */
    String[] callers();
}
