package com.carddemo.batch.batchwindow;

import com.carddemo.batch.framework.JclJobs;
import com.carddemo.common.traceability.CobolSource;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.batch.core.job.Job;
import org.springframework.batch.core.step.Step;
import org.springframework.batch.core.step.StepContribution;
import org.springframework.batch.infrastructure.repeat.RepeatStatus;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

/**
 * Jobs {@code CLOSEFIL} (step CLCIFIL) and {@code OPENFIL} (step OPCIFIL): the SDSF {@code /F CICSAWSA,'CEMT SET
 * FIL(x) CLO|OPE'} commands become the batch window of {@link BatchWindow}. {@link #closeFiles} and
 * {@link #openFiles} are the steps a flow puts around its batch jobs; they run again on every restart
 * ({@code allowStartIfComplete}), so a restarted flow re-closes its files even if an operator cleared its row.
 */
@Configuration(proxyBeanMethods = false)
@CobolSource(program = "CLOSEFIL")
@CobolSource(program = "OPENFIL")
public class BatchWindowJobConfiguration {

    public static final String CLOSE_JOB = "CLOSEFIL";
    public static final String OPEN_JOB = "OPENFIL";
    private static final Logger log = LoggerFactory.getLogger(BatchWindowJobConfiguration.class);

    @Bean
    Job closeFilJob(JclJobs jcl, BatchWindow window) {
        return jcl.job(CLOSE_JOB).start(closeFiles(jcl, window)).build();
    }

    @Bean
    Job openFilJob(JclJobs jcl, BatchWindow window) {
        return jcl.job(OPEN_JOB).start(openFiles(jcl, window)).build();
    }

    /** CLCIFIL EXEC PGM=SDSF: {@code CEMT SET FIL(TRANSACT|CCXREF|ACCTDAT|CXACAIX|USRSEC) CLO}. */
    @CobolSource(program = "CLOSEFIL")
    public static Step closeFiles(JclJobs jcl, BatchWindow window) {
        return jcl.tasklet("CLCIFIL", (contribution, context) -> close(contribution, window))
                .allowStartIfComplete(true).build();
    }

    /** OPCIFIL EXEC PGM=SDSF: {@code CEMT SET FIL(...) OPE} for the files this job instance closed. */
    @CobolSource(program = "OPENFIL")
    public static Step openFiles(JclJobs jcl, BatchWindow window) {
        return jcl.tasklet("OPCIFIL", (contribution, context) -> open(contribution, window))
                .allowStartIfComplete(true).build();
    }

    @CobolSource(program = "CLOSEFIL")
    static RepeatStatus close(StepContribution contribution, BatchWindow window) {
        var job = contribution.getStepExecution().getJobExecution();
        window.close(job.getJobInstanceId(), job.getJobInstance().getJobName(), BatchWindow.FILES);
        log.info("CLOSEFIL: job instance {} closed {}", job.getJobInstanceId(), BatchWindow.FILES);
        return RepeatStatus.FINISHED;
    }

    @CobolSource(program = "OPENFIL")
    static RepeatStatus open(StepContribution contribution, BatchWindow window) {
        var job = contribution.getStepExecution().getJobExecution();
        long instance = job.getJobInstanceId();
        boolean removed = window.open(instance);
        if (OPEN_JOB.equals(job.getJobInstance().getJobName())) {
            removed |= window.openStandalone(CLOSE_JOB) > 0;
        }
        log.info("OPENFIL: job instance {} {}; closed now: {}", instance,
                removed ? "reopened its files" : "held no window", window.closedFiles());
        return RepeatStatus.FINISHED;
    }
}
