package com.carddemo.batch.framework;

import static org.assertj.core.api.Assertions.assertThat;

import java.util.OptionalLong;
import java.util.concurrent.CompletableFuture;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;

/** BATCH only on the thread of a running job execution (ADR-0008 / architecture §10, L37). */
class BatchJobIdentityTest {

    private final BatchJobIdentity identity = new BatchJobIdentity();

    @AfterEach
    void leave() {
        BatchJobIdentity.leave();
    }

    @Test
    void noJobMeansNoBatchIdentity() {
        assertThat(identity.batchJobExecution()).isEmpty();
    }

    @Test
    void runningJobCarriesItsExecutionIdUntilItEnds() {
        BatchJobIdentity.enter(42);
        assertThat(identity.batchJobExecution()).isEqualTo(OptionalLong.of(42));
        BatchJobIdentity.leave();
        assertThat(identity.batchJobExecution()).isEmpty();
    }

    @Test
    void otherThreadsDoNotSeeTheJob() throws Exception {
        BatchJobIdentity.enter(7);
        assertThat(CompletableFuture.supplyAsync(identity::batchJobExecution).get()).isEmpty();
    }
}
