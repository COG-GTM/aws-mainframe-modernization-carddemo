package com.carddemo.batch.framework;

import com.carddemo.common.traceability.NoCobolSource;
import org.springframework.batch.core.job.parameters.DefaultJobParametersValidator;
import org.springframework.batch.core.job.builder.JobBuilder;
import org.springframework.batch.core.job.parameters.InvalidJobParametersException;
import org.springframework.batch.core.job.parameters.JobParametersValidator;
import java.nio.file.Files;
import java.nio.file.Path;
import org.springframework.batch.core.listener.StepExecutionListener;
import org.springframework.batch.core.repository.JobRepository;
import org.springframework.batch.core.step.builder.ChunkOrientedStepBuilder;
import org.springframework.batch.core.step.builder.StepBuilder;
import org.springframework.batch.core.step.builder.TaskletStepBuilder;
import org.springframework.batch.core.step.tasklet.Tasklet;
import org.springframework.stereotype.Component;
import org.springframework.transaction.PlatformTransactionManager;

/**
 * Builders every batch port uses so that jobs carry the JCL member name, steps the JCL step name (ADR-0010), and both
 * get {@link JclJobListener} (return codes, MAXCC, abends, frozen run timestamp).
 */
@Component
@NoCobolSource(reason = "Job/step builders shared by every JCL port")
public class JclJobs {

    private final JobRepository jobRepository;
    private final PlatformTransactionManager transactionManager;
    private final JclJobListener listener;

    public JclJobs(JobRepository jobRepository, PlatformTransactionManager transactionManager, JclJobListener listener) {
        this.jobRepository = jobRepository;
        this.transactionManager = transactionManager;
        this.listener = listener;
    }

    /** A job named after its JCL member, e.g. {@code POSTTRAN}. */
    public JobBuilder job(String jclMember) {
        return new JobBuilder(jclMember, jobRepository).listener(listener);
    }

    /**
     * Rejects a launch that does not bind every listed input DD ({@code --dd=NAME=...}), or binds one to a file that
     * does not exist, before any step runs (L23),
     * e.g. {@code jcl.job("READACCT").validator(jcl.requiredDds("ACCTFILE"))}. The launch ends {@code NOT RUN RC=16}.
     */
    public JobParametersValidator requiredDds(String... ddNames) {
        String[] keys = java.util.Arrays.stream(ddNames).map(dd -> BatchCommandLine.DD_PREFIX + dd)
                .toArray(String[]::new);
        DefaultJobParametersValidator required = new DefaultJobParametersValidator(keys, new String[0]);
        return parameters -> {
            required.validate(parameters);
            for (String key : keys) {
                String reference = parameters.getString(key);
                if (!GdgCatalog.isRelativeReference(reference) && !Files.isRegularFile(Path.of(reference))) {
                    throw new InvalidJobParametersException(key + " names no readable file: " + reference);
                }
            }
        };
    }

    /** A chunk step named after its JCL step, e.g. {@code STEP15}; restartable from the last committed chunk. */
    public <I, O> ChunkOrientedStepBuilder<I, O> chunk(String jclStep, int chunkSize) {
        return new ChunkOrientedStepBuilder<I, O>(jclStep, jobRepository, chunkSize)
                .transactionManager(transactionManager)
                .listener((StepExecutionListener) listener);
    }

    /** A single-call step named after its JCL step. */
    public TaskletStepBuilder tasklet(String jclStep, Tasklet tasklet) {
        return new StepBuilder(jclStep, jobRepository)
                .listener((StepExecutionListener) listener)
                .tasklet(tasklet, transactionManager);
    }

    /** The JCL job/step listener, for steps not built here ({@link ChainedJobStep}). */
    public JclJobListener listener() {
        return listener;
    }

    public JobRepository jobRepository() {
        return jobRepository;
    }
}
