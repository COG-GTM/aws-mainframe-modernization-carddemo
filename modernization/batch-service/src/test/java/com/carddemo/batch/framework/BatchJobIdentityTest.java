package com.carddemo.batch.framework;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.common.security.ServiceCallerIdentity;
import java.util.Optional;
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
        assertThat(identity.batchJob()).isEmpty();
    }

    @Test
    void runningJobCarriesItsNameAndExecutionIdUntilItEnds() {
        BatchJobIdentity.enter("INTCALC", 42);
        assertThat(identity.batchJob()).isEqualTo(Optional.of(new ServiceCallerIdentity.BatchJob("INTCALC", 42)));
        BatchJobIdentity.leave();
        assertThat(identity.batchJob()).isEmpty();
    }

    @Test
    void otherThreadsDoNotSeeTheJob() throws Exception {
        BatchJobIdentity.enter("INTCALC", 7);
        assertThat(CompletableFuture.supplyAsync(identity::batchJob).get()).isEmpty();
    }
}
