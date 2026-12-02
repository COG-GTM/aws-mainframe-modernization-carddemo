package com.carddemo.common.web;

import static org.assertj.core.api.Assertions.assertThat;
import static org.junit.jupiter.api.Assertions.assertTimeoutPreemptively;

import java.time.Clock;
import java.time.Duration;
import java.time.Instant;
import java.time.ZoneOffset;
import java.util.List;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import org.junit.jupiter.api.Test;
import org.springframework.mock.web.MockFilterChain;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;

class BatchWindowFilterTest {

    private final AtomicReference<Set<String>> closed = new AtomicReference<>(Set.of());
    private final AtomicInteger fetches = new AtomicInteger();
    private final BatchWindowProperties properties = new BatchWindowProperties("http://batch",
            Set.of("ACCTDAT", "CXACAIX"), List.of("/api/v1/auth/"), Duration.ZERO);

    private BatchWindowFilter filter(BatchWindowProperties props) {
        return new BatchWindowFilter(props, () -> {
            fetches.incrementAndGet();
            Set<String> files = closed.get();
            if (files == null) {
                throw new IllegalStateException("batch-service down");
            }
            return files;
        }, Clock.fixed(Instant.parse("2022-07-18T00:00:00Z"), ZoneOffset.UTC));
    }

    private MockHttpServletResponse call(BatchWindowFilter filter, String path) throws Exception {
        MockHttpServletRequest request = new MockHttpServletRequest("GET", path);
        MockHttpServletResponse response = new MockHttpServletResponse();
        filter.doFilter(request, response, new MockFilterChain());
        return response;
    }

    @Test
    void openFilesPass() throws Exception {
        closed.set(Set.of("TRANSACT", "USRSEC"));
        assertThat(call(filter(properties), "/api/v1/accounts/00000000001").getStatus()).isEqualTo(200);
    }

    @Test
    void aClosedFileOfTheServiceAnswersNotOpen() throws Exception {
        closed.set(Set.of("TRANSACT", "CCXREF", "ACCTDAT", "CXACAIX", "USRSEC"));
        MockHttpServletResponse response = call(filter(properties), "/api/v1/accounts/00000000001");
        assertThat(response.getStatus()).isEqualTo(503);
        assertThat(response.getContentAsString()).contains("\"code\":\"NOTOPEN\"")
                .contains("File ACCTDAT, CXACAIX is closed for the batch window");
    }

    @Test
    void internalActuatorAndExemptPathsPassWhileClosed() throws Exception {
        closed.set(Set.of("ACCTDAT"));
        BatchWindowFilter filter = filter(properties);
        for (String path : List.of("/internal/v1/accounts/1", "/actuator/health", "/api/v1/auth/signon")) {
            assertThat(call(filter, path).getStatus()).as(path).isEqualTo(200);
        }
        assertThat(fetches).hasValue(0);
    }

    @Test
    void aFailedPollClosesEveryFileOfTheService() throws Exception {
        closed.set(null);
        BatchWindowFilter filter = filter(properties);
        MockHttpServletResponse response = call(filter, "/api/v1/accounts/1");
        assertThat(response.getStatus()).as("no list yet").isEqualTo(503);
        assertThat(response.getContentAsString()).contains("File ACCTDAT, CXACAIX is closed for the batch window");
        closed.set(Set.of());
        assertThat(call(filter, "/api/v1/accounts/1").getStatus()).as("next poll succeeds").isEqualTo(200);
    }

    @Test
    void requestsDuringARefreshDoNotWaitForIt() throws Exception {
        CountDownLatch polling = new CountDownLatch(1);
        CountDownLatch release = new CountDownLatch(1);
        BatchWindowFilter filter = new BatchWindowFilter(properties, () -> {
            polling.countDown();
            try {
                release.await();
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
            }
            return Set.of();
        }, Clock.fixed(Instant.parse("2022-07-18T00:00:00Z"), ZoneOffset.UTC));
        Thread poller = new Thread(() -> filter.closedFiles());
        poller.start();
        try {
            assertThat(polling.await(5, TimeUnit.SECONDS)).isTrue();
            int status = assertTimeoutPreemptively(Duration.ofSeconds(5), () -> call(filter, "/api/v1/accounts/1"))
                    .getStatus();
            assertThat(status).as("closed until the first poll").isEqualTo(503);
        } finally {
            release.countDown();
            poller.join(5000);
        }
        assertThat(call(filter, "/api/v1/accounts/1").getStatus()).isEqualTo(200);
    }

    @Test
    void aBatchWindowUrlNeedsAClientSecret() {
        org.assertj.core.api.Assertions.assertThatThrownBy(() -> BatchWindowFilter.fromBatchService("http://batch", null))
                .isInstanceOf(IllegalStateException.class).hasMessageContaining("client-secret");
    }

    @Test
    void theListIsCachedForTheTtl() throws Exception {
        BatchWindowFilter filter = filter(new BatchWindowProperties("http://batch", Set.of("ACCTDAT"), null,
                Duration.ofSeconds(5)));
        closed.set(Set.of("ACCTDAT"));
        call(filter, "/api/v1/accounts/1");
        closed.set(Set.of());
        assertThat(call(filter, "/api/v1/accounts/1").getStatus()).isEqualTo(503);
        assertThat(fetches).hasValue(1);
    }
}
