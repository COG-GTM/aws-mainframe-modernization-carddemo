package com.aws.carddemo.batch;

import java.time.Clock;
import java.time.LocalDate;
import java.util.Map;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.scheduling.annotation.Scheduled;
import org.springframework.stereotype.Component;

/**
 * Replaces the Control-M / CA7 schedule (app/scheduler): POSTTRAN runs daily; the MONTHLY-InterestCalculation
 * folder (INTCALC) and statements (CREASTMT) run once per cycle, each only after a successful predecessor.
 */
@Component
@ConditionalOnProperty(prefix = "carddemo.scheduler", name = "enabled", havingValue = "true")
public class NightlyBatchScheduler {

    private static final Logger log = LoggerFactory.getLogger(NightlyBatchScheduler.class);

    private final BatchJobService batch;
    private final Clock clock;

    public NightlyBatchScheduler(BatchJobService batch, Clock clock) {
        this.batch = batch;
        this.clock = clock;
    }

    @Scheduled(cron = "${carddemo.scheduler.cron}")
    public void runDailyPosting() throws Exception {
        JobRunResponse post = batch.run(BatchJobsConfig.POST_TRANSACTIONS, Map.of());
        log.info("{} finished: {}", post.jobName(), post.exitCode());
    }

    @Scheduled(cron = "${carddemo.scheduler.monthly-cron}")
    public void runMonthlyCycle() throws Exception {
        // Control-M: the month-end close waits for a successful POSTTRAN.
        String posting = batch.lastStatus(BatchJobsConfig.POST_TRANSACTIONS);
        if (posting != null && !"COMPLETED".equals(posting)) {
            log.warn("Skipping month-end interest/statements: last {} ended {}", BatchJobsConfig.POST_TRANSACTIONS,
                    posting);
            return;
        }
        JobRunResponse interest = batch.run(BatchJobsConfig.INTEREST_CALCULATION,
                Map.of("parmDate", LocalDate.now(clock).toString()));
        log.info("{} finished: {}", interest.jobName(), interest.exitCode());
        if (!"COMPLETED".equals(interest.status())) {
            return;
        }
        JobRunResponse stmt = batch.run(BatchJobsConfig.STATEMENTS, Map.of());
        log.info("{} finished: {}", stmt.jobName(), stmt.exitCode());
    }
}
