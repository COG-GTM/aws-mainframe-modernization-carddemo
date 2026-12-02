package com.carddemo.common.web;

import com.carddemo.common.traceability.NoCobolSource;
import java.time.Duration;
import java.util.List;
import java.util.Set;
import org.springframework.boot.context.properties.ConfigurationProperties;

/**
 * {@code carddemo.batch-window.*}: where batch-service publishes the closed files, which CICS files this service's
 * online APIs read or write, and the paths the window never applies to (prefixes; {@code /api/v1/batch/} is always
 * exempt).
 *
 * @param url         batch-service base URL; blank turns the window check off
 * @param files       CICS files (e.g. ACCTDAT, CXACAIX) this service's {@code /api/**} requests touch
 * @param exemptPaths path prefixes the window does not apply to (e.g. sign-on)
 * @param cacheTtl    how long a fetched closed-file list is used before it is fetched again
 */
@ConfigurationProperties("carddemo.batch-window")
@NoCobolSource(reason = "Service configuration")
public record BatchWindowProperties(String url, Set<String> files, List<String> exemptPaths, Duration cacheTtl) {

    public BatchWindowProperties {
        files = files == null ? Set.of() : Set.copyOf(files);
        exemptPaths = exemptPaths == null ? List.of() : List.copyOf(exemptPaths);
        cacheTtl = cacheTtl == null ? Duration.ofSeconds(5) : cacheTtl;
    }
}
