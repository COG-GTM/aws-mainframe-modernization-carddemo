package com.carddemo.common.web;

import com.carddemo.common.error.CicsResp;
import com.carddemo.common.security.InternalApiClients;
import com.carddemo.common.security.ServiceTokens;
import com.carddemo.common.traceability.CobolSource;
import jakarta.servlet.FilterChain;
import jakarta.servlet.ServletException;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.time.Clock;
import java.time.Instant;
import java.util.List;
import java.util.Set;
import java.util.TreeSet;
import java.util.function.Supplier;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.http.MediaType;
import org.springframework.web.filter.OncePerRequestFilter;

/**
 * Honours the CLOSEFIL/OPENFIL batch window (architecture.md §8): while batch-service reports one of this service's
 * CICS files closed, every online {@code /api/**} request answers 503 {@code NOTOPEN}, as a CICS file request on a
 * closed file fails with RESP NOTOPEN. {@code /api/v1/batch/**}, {@code /internal/**}, actuator and the configured
 * exempt paths always pass. The closed-file list is cached for {@code cache-ttl}; if batch-service cannot be reached
 * the last list fetched is kept (none before the first fetch), so an outage of batch-service does not close files.
 */
@CobolSource(program = "CLOSEFIL", note = "CEMT SET FILE CLOSED: CICS file requests then fail with RESP NOTOPEN")
public class BatchWindowFilter extends OncePerRequestFilter {

    static final String MESSAGE = "File %s is closed for the batch window. Please try again later";
    private static final Logger log = LoggerFactory.getLogger(BatchWindowFilter.class);

    private final BatchWindowProperties properties;
    private final Supplier<Set<String>> closedFiles;
    private final Clock clock;
    private volatile Set<String> cached = Set.of();
    private volatile Instant fetchedAt = Instant.MIN;

    public BatchWindowFilter(BatchWindowProperties properties, Supplier<Set<String>> closedFiles, Clock clock) {
        this.properties = properties;
        this.closedFiles = closedFiles;
        this.clock = clock;
    }

    @Override
    protected boolean shouldNotFilter(HttpServletRequest request) {
        String path = request.getRequestURI().substring(request.getContextPath().length());
        if (properties.files().isEmpty() || !path.startsWith("/api/") || path.startsWith("/api/v1/batch/")) {
            return true;
        }
        return properties.exemptPaths().stream().anyMatch(path::startsWith);
    }

    @Override
    protected void doFilterInternal(HttpServletRequest request, HttpServletResponse response, FilterChain chain)
            throws ServletException, IOException {
        Set<String> closed = new TreeSet<>(closedFiles());
        closed.retainAll(properties.files());
        if (closed.isEmpty()) {
            chain.doFilter(request, response);
            return;
        }
        String traceId = traceId();
        log.warn("{} {} program=CLOSEFIL files={} traceId={}", CicsResp.NOTOPEN.status().value(), CicsResp.NOTOPEN,
                closed, traceId);
        response.setStatus(CicsResp.NOTOPEN.status().value());
        response.setContentType(MediaType.APPLICATION_JSON_VALUE);
        response.setCharacterEncoding(StandardCharsets.UTF_8.name());
        response.getWriter().write("{\"status\":" + CicsResp.NOTOPEN.status().value() + ",\"code\":\""
                + CicsResp.NOTOPEN.name() + "\",\"message\":\"" + MESSAGE.formatted(String.join(", ", closed))
                + "\",\"program\":\"CLOSEFIL\",\"traceId\":\"" + traceId + "\"}");
    }

    private static String traceId() {
        String fromMdc = org.slf4j.MDC.get("traceId");
        if (fromMdc != null && !fromMdc.isBlank()) {
            return fromMdc;
        }
        byte[] id = new byte[16];
        java.util.concurrent.ThreadLocalRandom.current().nextBytes(id);
        return java.util.HexFormat.of().formatHex(id);
    }

    /** One refresh at a time: requests arriving meanwhile wait for it instead of each calling batch-service. */
    synchronized Set<String> closedFiles() {
        Instant now = clock.instant();
        if (fetchedAt.plus(properties.cacheTtl()).isAfter(now)) {
            return cached;
        }
        try {
            cached = Set.copyOf(closedFiles.get());
        } catch (RuntimeException e) {
            log.warn("batch window: cannot read closed files from {} ({}); keeping {}", properties.url(),
                    e.getMessage(), cached);
        }
        fetchedAt = now;
        return cached;
    }

    /**
     * Fetches {@code GET /internal/v1/batch-window/closed-files} from batch-service with this service's token
     * ({@code internal} null: no client secret configured, the call goes without one and is refused).
     */
    static Supplier<Set<String>> fromBatchService(String url, InternalApiClients internal) {
        var timeouts = new org.springframework.http.client.SimpleClientHttpRequestFactory();
        timeouts.setConnectTimeout(java.time.Duration.ofSeconds(2));
        timeouts.setReadTimeout(java.time.Duration.ofSeconds(2));
        var builder = internal != null ? internal.forService(url, ServiceTokens.BATCH_CLIENT).mutate()
                : org.springframework.web.client.RestClient.builder().baseUrl(url);
        var client = builder.requestFactory(timeouts).build();
        return () -> {
            String[] files = client.get().uri("/internal/v1/batch-window/closed-files").retrieve().body(String[].class);
            return files == null ? Set.of() : Set.copyOf(List.of(files));
        };
    }
}
