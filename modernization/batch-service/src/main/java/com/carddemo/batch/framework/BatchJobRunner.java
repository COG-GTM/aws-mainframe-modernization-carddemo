package com.carddemo.batch.framework;

import com.carddemo.common.traceability.NoCobolSource;
import java.util.Map;
import java.util.TreeMap;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.batch.core.job.Job;
import org.springframework.batch.core.job.JobExecution;
import org.springframework.batch.core.job.parameters.InvalidJobParametersException;
import org.springframework.batch.core.launch.JobExecutionAlreadyRunningException;
import org.springframework.batch.core.launch.JobInstanceAlreadyCompleteException;
import org.springframework.batch.core.launch.JobOperator;
import org.springframework.batch.core.launch.JobRestartException;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.stereotype.Component;

/**
 * Launches a job by JCL member name. Launching the parameters of a {@code FAILED} or {@code STOPPED} instance restarts
 * it from the failed step (and, in a chunk step, from the last committed chunk); a {@code COMPLETED} instance is not
 * run again (L22).
 */
@Component
@NoCobolSource(reason = "Job submission (JES): resolves the JCL member and launches it")
public class BatchJobRunner {

    private static final Logger log = LoggerFactory.getLogger(BatchJobRunner.class);

    private final Map<String, Job> jobs = new TreeMap<>();
    private final JobOperator jobOperator;
    private final ObjectProvider<BatchCycleLock> cycleLock;

    public BatchJobRunner(ObjectProvider<Job> jobs, JobOperator jobOperator, ObjectProvider<BatchCycleLock> cycleLock) {
        this.cycleLock = cycleLock;
        jobs.orderedStream().forEach(j -> {
            if (this.jobs.put(j.getName(), j) != null) {
                throw new IllegalStateException("two jobs are named " + j.getName());
            }
        });
        this.jobOperator = jobOperator;
    }

    public java.util.Set<String> jobNames() {
        return jobs.keySet();
    }

    public BatchRunResult run(BatchCommandLine command) {
        Job job = jobs.get(command.job());
        if (job == null) {
            return notRun(command, "no job " + command.job() + " (known: " + jobs.keySet() + ")");
        }
        BatchCycleLock lock = cycleLock.getIfAvailable();
        try (BatchCycleLock.Held held = lock == null ? () -> { } : lock.acquire(command.job())) {
            JobExecution execution = jobOperator.start(job, command.toJobParameters());
            BatchRunResult result = BatchRunResult.ran(execution);
            log.info("JOB {} execution {} exit code {}", command.job(), execution.getId(), result.returnCode());
            return result;
        } catch (JobInstanceAlreadyCompleteException e) {
            return notRun(command, "instance already completed; it is not run again: " + e.getMessage());
        } catch (JobExecutionAlreadyRunningException e) {
            return notRun(command, "instance is already running: " + e.getMessage());
        } catch (BatchCycleLock.CycleRunningException | JobRestartException | InvalidJobParametersException e) {
            return notRun(command, e.getMessage());
        }
    }

    private static BatchRunResult notRun(BatchCommandLine command, String reason) {
        log.error("JOB {} NOT RUN RC={}: {}", command.job(), ReturnCode.ABEND, reason);
        return BatchRunResult.notRun(reason);
    }
}
