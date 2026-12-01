package com.aws.carddemo.batch;

import java.time.LocalDate;
import java.util.Map;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.scheduling.annotation.Scheduled;
import org.springframework.stereotype.Component;

/**
 * Replaces the CA7 / Control-M schedule (app/scheduler): POSTTRAN -> INTCALC -> CREASTMT, each
 * successor only after a successful (or rejects-only) predecessor.
 */
@Component
@ConditionalOnProperty(prefix = "carddemo.scheduler", name = "enabled", havingValue = "true")
public class NightlyBatchScheduler {

    private static final Logger log = LoggerFactory.getLogger(NightlyBatchScheduler.class);

    private final BatchJobService batch;

    public NightlyBatchScheduler(BatchJobService batch) {
        this.batch = batch;
    }

    @Scheduled(cron = "${carddemo.scheduler.cron}")
    public void runNightlyCycle() throws Exception {
        JobRunResponse post = batch.run(BatchJobsConfig.POST_TRANSACTIONS, Map.of());
        log.info("{} finished: {}", post.jobName(), post.exitCode());
        if (!"COMPLETED".equals(post.status())) {
            return;
        }
        JobRunResponse interest = batch.run(BatchJobsConfig.INTEREST_CALCULATION,
                Map.of("parmDate", LocalDate.now().toString()));
        log.info("{} finished: {}", interest.jobName(), interest.exitCode());
        if (!"COMPLETED".equals(interest.status())) {
            return;
        }
        JobRunResponse stmt = batch.run(BatchJobsConfig.STATEMENTS, Map.of());
        log.info("{} finished: {}", stmt.jobName(), stmt.exitCode());
    }
}
