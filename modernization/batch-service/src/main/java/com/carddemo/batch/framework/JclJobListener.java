package com.carddemo.batch.framework;

import com.carddemo.common.security.ServiceTokenClient;
import com.carddemo.common.traceability.NoCobolSource;
import java.time.Clock;
import java.time.LocalDateTime;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.batch.core.BatchStatus;
import org.springframework.batch.core.ExitStatus;
import org.springframework.batch.core.job.JobExecution;
import org.springframework.batch.core.listener.JobExecutionListener;
import org.springframework.batch.core.listener.StepExecutionListener;
import org.springframework.batch.core.repository.JobRepository;
import org.springframework.batch.core.step.StepExecution;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Component;

/**
 * Applied to every CardDemo job and step by {@link JclJobs}: freezes the run timestamp per job instance (reused on
 * restart, L15), records each step's {@code RETURN-CODE} ({@code RC0004}) or abend in its exit description, and ends
 * the job with MAXCC over the latest execution of every step of the instance, so a restart keeps the codes of the
 * steps it skipped. Abends are logged with their code, program, paragraph and step. While the job runs, internal calls
 * from its thread carry the {@code BATCH} identity ({@link BatchJobIdentity}).
 */
@Component
@NoCobolSource(reason = "JES job/step termination: condition codes, MAXCC and abend messages")
public class JclJobListener implements JobExecutionListener, StepExecutionListener {

    /** Job execution-context key of the frozen run timestamp ({@code FUNCTION CURRENT-DATE} for the instance). */
    public static final String RUN_TIMESTAMP = "RUN-TIMESTAMP";

    private static final Logger log = LoggerFactory.getLogger(JclJobListener.class);

    private final JobRepository jobRepository;
    private final ObjectProvider<ServiceTokenClient> serviceTokens;
    private final Clock clock;

    @Autowired
    public JclJobListener(JobRepository jobRepository, ObjectProvider<ServiceTokenClient> serviceTokens) {
        this(jobRepository, serviceTokens, Clock.systemDefaultZone());
    }

    JclJobListener(JobRepository jobRepository, ObjectProvider<ServiceTokenClient> serviceTokens, Clock clock) {
        this.jobRepository = jobRepository;
        this.serviceTokens = serviceTokens;
        this.clock = clock;
    }

    @Override
    public void beforeJob(JobExecution job) {
        String frozen = executions(job).stream()
                .map(e -> e.getExecutionContext().getString(RUN_TIMESTAMP, null))
                .filter(java.util.Objects::nonNull)
                .findFirst()
                .orElseGet(() -> LocalDateTime.now(clock).toString());
        job.getExecutionContext().putString(RUN_TIMESTAMP, frozen);
        BatchJobIdentity.enter(job.getJobInstance().getJobName(), job.getId());
        log.info("JOB {} STARTED instance={} execution={} parameters={}", job.getJobInstance().getJobName(),
                job.getJobInstanceId(), job.getId(), job.getJobParameters());
    }

    @Override
    public ExitStatus afterStep(StepExecution step) {
        String job = step.getJobExecution().getJobInstance().getJobName();
        if (step.getStatus() == BatchStatus.COMPLETED) {
            int rc = ReturnCode.of(step);
            log.info("JOB {} STEP {} ENDED RC={}", job, step.getStepName(), String.format("%04d", rc));
            return ExitStatus.COMPLETED.addExitDescription(ReturnCode.exitCode(rc));
        }
        BatchAbendException abend = BatchAbendException.of(
                step.getFailureExceptions().isEmpty() ? null : step.getFailureExceptions().get(0), step.getStepName());
        log.error("JOB {} STEP {} ABEND {} PROGRAM {} PARAGRAPH {} - {}", job, step.getStepName(),
                abend.abendCodeText(), abend.program(), abend.paragraph(), abend.getMessage());
        return ExitStatus.FAILED.addExitDescription(ReturnCode.ABEND_EXIT_CODE + " " + abend.getMessage());
    }

    @Override
    public void afterJob(JobExecution job) {
        BatchJobIdentity.leave();
        serviceTokens.ifAvailable(tokens -> tokens.forgetJobExecution(job.getId()));
        String name = job.getJobInstance().getJobName();
        if (job.getStatus() == BatchStatus.COMPLETED) {
            int maxcc = latestStepExecutions(job).values().stream()
                    .mapToInt(ReturnCode::of).max().orElse(ReturnCode.NORMAL);
            job.setExitStatus(new ExitStatus(ReturnCode.exitCode(maxcc)));
            log.info("JOB {} ENDED MAXCC={}", name, String.format("%04d", maxcc));
            return;
        }
        BatchAbendException abend = job.getStepExecutions().stream()
                .filter(s -> s.getStatus() != BatchStatus.COMPLETED && !s.getFailureExceptions().isEmpty())
                .map(s -> BatchAbendException.of(s.getFailureExceptions().get(0), s.getStepName()))
                .findFirst()
                .orElseGet(() -> BatchAbendException.of(
                        job.getAllFailureExceptions().isEmpty() ? null : job.getAllFailureExceptions().get(0), name));
        job.setExitStatus(new ExitStatus(ReturnCode.ABEND_EXIT_CODE, abend.getMessage()));
        log.error("JOB {} ENDED ABEND {} PROGRAM {} PARAGRAPH {} RC={} status={}", name, abend.abendCodeText(),
                abend.program(), abend.paragraph(), ReturnCode.ABEND, job.getStatus());
    }

    private List<JobExecution> executions(JobExecution job) {
        return jobRepository.getJobExecutions(job.getJobInstance()).stream()
                .filter(e -> e.getId() != job.getId())
                .sorted(Comparator.comparingLong(JobExecution::getId))
                .toList();
    }

    /** Latest execution of every step of the instance, the current execution's steps included. */
    private Map<String, StepExecution> latestStepExecutions(JobExecution job) {
        Map<String, StepExecution> latest = new LinkedHashMap<>();
        for (JobExecution e : executions(job)) {
            e.getStepExecutions().forEach(s -> latest.put(s.getStepName(), s));
        }
        job.getStepExecutions().forEach(s -> latest.put(s.getStepName(), s));
        return latest;
    }
}
