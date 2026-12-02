package com.carddemo.batch.framework;

import com.carddemo.common.traceability.NoCobolSource;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.function.Function;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.batch.core.BatchStatus;
import org.springframework.batch.core.job.Job;
import org.springframework.batch.core.job.JobExecution;
import org.springframework.batch.core.launch.JobOperator;
import org.springframework.batch.core.repository.JobRepository;
import org.springframework.batch.core.step.AbstractStep;
import org.springframework.batch.core.step.StepExecution;
import org.springframework.batch.infrastructure.item.ExecutionContext;

/**
 * One JCL job run as a step of a scheduled chain (a CA7 trigger / Control-M IN condition): the step launches the job
 * as its own Spring Batch job instance and ends with its return code. A job that abends or ends above RC 4 fails the
 * step, so the chain stops there, as the scheduler holds the successors of a job that ends above its condition code.
 * <p>
 * Rerunning the chain (restarting its instance) runs this step again with the same parameters, so the job's own
 * restart takes over: a {@code FAILED} instance restarts from its failed step (INTCALC from STEP15 and its TCATBALF
 * snapshot, TRANBKP from its STEP05 delete). A job that already ended RC 4 or less is not run again. A job that ended
 * above RC 4 without abending is complete, and Spring Batch does not rerun a complete instance, so it is resubmitted as
 * a new instance, {@link #ATTEMPT} {@code 2, 3, ...}, as an operator resubmits it on z/OS.
 */
@NoCobolSource(reason = "Scheduler dependency between two JCL jobs (CA7 trigger, Control-M IN/OUT condition)")
public class ChainedJobStep extends AbstractStep {

    /** Identifying parameter of the job's resubmissions after an RC above 4. */
    public static final String ATTEMPT = "CHAIN-ATTEMPT";
    /** Step execution context: the job instance and return code this step ran. */
    public static final String JOB_INSTANCE = "CHAIN.JOB-INSTANCE";
    private static final String ATTEMPT_KEY = "CHAIN.ATTEMPT";
    private static final Logger log = LoggerFactory.getLogger(ChainedJobStep.class);

    private final Job job;
    private final JobOperator jobOperator;
    private final Function<StepExecution, BatchCommandLine> command;
    private final Function<StepExecution, String> notScheduled;

    /**
     * @param command the job's EXEC/DD statements for this chain execution; their {@code PARM} and {@code --param}
     *                values must be the same on every rerun of the chain, so they identify the same job instance
     */
    public ChainedJobStep(JclJobs jcl, JobOperator jobOperator, Job job, Function<StepExecution, BatchCommandLine> command) {
        this(jcl, jobOperator, job, command, step -> null);
    }

    /**
     * @param notScheduled why the job is not scheduled in this chain execution (its calendar condition is false), or
     *                     null when it is: an unscheduled job is not run and the step ends RC 0, as CA-7 skips a job
     *                     not scheduled that day without holding its successors
     */
    public ChainedJobStep(JclJobs jcl, JobOperator jobOperator, Job job, Function<StepExecution, BatchCommandLine> command,
                          Function<StepExecution, String> notScheduled) {
        super(jcl.jobRepository());
        this.notScheduled = notScheduled;
        setName(job.getName());
        this.job = job;
        this.jobOperator = jobOperator;
        this.command = command;
        registerStepExecutionListener(jcl.listener());
    }

    @Override
    protected void doExecute(StepExecution step) throws Exception {
        String skip = notScheduled.apply(step);
        if (skip != null) {
            log.info("CHAIN {} job {} not scheduled: {}; skipped RC=0000", stepJob(step), job.getName(), skip);
            ReturnCode.set(step, ReturnCode.NORMAL);
            return;
        }
        ExecutionContext context = step.getExecutionContext();
        BatchCommandLine base = command.apply(step);
        int attempt = context.getInt(ATTEMPT_KEY, 1);
        BatchCommandLine submit = attempt(base, attempt);
        JobExecution last = getJobRepository().getLastJobExecution(job.getName(), submit.toJobParameters());
        if (last != null && last.getStatus() == BatchStatus.COMPLETED) {
            int rc = ReturnCode.of(last);
            if (rc <= ReturnCode.WARNING) {
                log.info("CHAIN {} job {} instance {} already ended RC={}: not run again", stepJob(step),
                        job.getName(), last.getJobInstanceId(), ReturnCode.exitCode(rc));
                end(step, last, rc);
                return;
            }
            attempt++;
            context.putInt(ATTEMPT_KEY, attempt);
            submit = attempt(base, attempt);
        }
        JobExecution execution = jobOperator.start(job, submit.toJobParameters());
        int rc = ReturnCode.of(execution);
        end(step, execution, rc);
        if (execution.getStatus() != BatchStatus.COMPLETED || rc > ReturnCode.WARNING) {
            throw new IllegalStateException("job " + job.getName() + " instance " + execution.getJobInstanceId()
                    + " ended " + (execution.getStatus() == BatchStatus.COMPLETED ? "RC=" + String.format("%04d", rc)
                    : "ABEND (" + execution.getExitStatus().getExitDescription() + ")")
                    + ": the chain stops; rerun it to rerun " + job.getName());
        }
    }

    private static void end(StepExecution step, JobExecution job, int rc) {
        step.getExecutionContext().putLong(JOB_INSTANCE, job.getJobInstanceId());
        ReturnCode.set(step, rc);
    }

    private static String stepJob(StepExecution step) {
        return step.getJobExecution().getJobInstance().getJobName();
    }

    private static BatchCommandLine attempt(BatchCommandLine command, int attempt) {
        if (attempt == 1) {
            return command;
        }
        Map<String, String> params = new LinkedHashMap<>(command.params());
        params.put(ATTEMPT, Integer.toString(attempt));
        return new BatchCommandLine(command.job(), command.parm(), params, command.dds(), command.sysin());
    }
}
