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
import java.util.concurrent.locks.ReentrantLock;
import java.util.function.Supplier;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.http.MediaType;
import org.springframework.web.filter.OncePerRequestFilter;

/**
 * Honours the CLOSEFIL/OPENFIL batch window (architecture.md §8): while batch-service reports one of this service's
 * CICS files closed, every online {@code /api/**} request answers 503 {@code NOTOPEN}, as a CICS file request on a
 * closed file fails with RESP NOTOPEN. {@code /internal/**}, actuator and the configured exempt paths always pass.
 * The closed-file list is cached for {@code cache-ttl}. The poll fails closed: if batch-service cannot be reached or
 * refuses the call, all of this service's files count as closed until a poll succeeds (residual-risks R13).
 */
@CobolSource(program = "CLOSEFIL", note = "CEMT SET FILE CLOSED: CICS file requests then fail with RESP NOTOPEN")
public class BatchWindowFilter extends OncePerRequestFilter {

    static final String MESSAGE = "File %s is closed for the batch window. Please try again later";
    private static final Logger log = LoggerFactory.getLogger(BatchWindowFilter.class);

    private final BatchWindowProperties properties;
    private final Supplier<Set<String>> closedFiles;
    private final Clock clock;
    private final ReentrantLock refreshing = new ReentrantLock();
    private volatile Set<String> cached;
    private volatile Instant fetchedAt = Instant.MIN;

    public BatchWindowFilter(BatchWindowProperties properties, Supplier<Set<String>> closedFiles, Clock clock) {
        this.properties = properties;
        this.closedFiles = closedFiles;
        this.clock = clock;
        this.cached = Set.copyOf(properties.files());
    }

    @Override
    protected boolean shouldNotFilter(HttpServletRequest request) {
        String path = request.getRequestURI().substring(request.getContextPath().length());
        if (properties.files().isEmpty() || !path.startsWith("/api/")) {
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

    /**
     * One refresh at a time. Requests arriving meanwhile do not wait for it (they would hold servlet threads while
     * the poll fetches a token): they get the last list, or every file closed before the first poll completes.
     */
    Set<String> closedFiles() {
        if (fresh(clock.instant()) || !refreshing.tryLock()) {
            return cached;
        }
        try {
            Instant now = clock.instant();
            if (fresh(now)) {
                return cached;
            }
            try {
                cached = Set.copyOf(closedFiles.get());
            } catch (RuntimeException e) {
                cached = Set.copyOf(properties.files());
                log.warn("batch window: cannot read closed files from {} ({}); treating {} as closed",
                        properties.url(), e.getMessage(), cached);
            }
            fetchedAt = now;
            return cached;
        } finally {
            refreshing.unlock();
        }
    }

    private boolean fresh(Instant now) {
        return fetchedAt.plus(properties.cacheTtl()).isAfter(now);
    }

    /** Fetches {@code GET /internal/v1/batch-window/closed-files} from batch-service with this service's token. */
    static Supplier<Set<String>> fromBatchService(String url, InternalApiClients internal) {
        if (internal == null) {
            throw new IllegalStateException(
                    "carddemo.internal-auth.client-secret is required to poll the batch window at " + url);
        }
        var timeouts = new org.springframework.http.client.SimpleClientHttpRequestFactory();
        timeouts.setConnectTimeout(java.time.Duration.ofSeconds(2));
        timeouts.setReadTimeout(java.time.Duration.ofSeconds(2));
        var client = internal.forService(url, ServiceTokens.BATCH_CLIENT).mutate().requestFactory(timeouts).build();
        return () -> {
            String[] files = client.get().uri("/internal/v1/batch-window/closed-files").retrieve().body(String[].class);
            return files == null ? Set.of() : Set.copyOf(List.of(files));
        };
    }
}
