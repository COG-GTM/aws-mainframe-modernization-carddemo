package com.carddemo.batch.waitstep;

import com.carddemo.batch.framework.BatchAbendException;
import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.batch.framework.JclJobs;
import com.carddemo.batch.utility.JobFiles;
import com.carddemo.common.traceability.CobolSource;
import com.carddemo.common.traceability.NoCobolSource;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.util.Arrays;
import org.springframework.batch.core.job.Job;
import org.springframework.batch.core.scope.context.ChunkContext;
import org.springframework.batch.core.step.StepContribution;
import org.springframework.batch.infrastructure.repeat.RepeatStatus;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

/**
 * Job {@code WAITSTEP} (app/jcl/WAITSTEP.jcl): step WAIT runs COBSWAIT, which ACCEPTs the first 8 bytes of SYSIN
 * ({@code --sysin=path}, e.g. {@code 00003600}) into {@code PARM-VALUE X(8)}, MOVEs them to
 * {@code MVSWAIT-TIME 9(8) COMP} and CALLs the MVSWAIT Assembler routine, which waits that many hundredths of a
 * second (STIMER WAIT,BINTVL). A SYSIN value that is not 8 digits abends U0999 instead of waiting an undefined time.
 */
@Configuration(proxyBeanMethods = false)
@CobolSource(program = "WAITSTEP")
@CobolSource(program = "COBSWAIT")
@CobolSource(program = "MVSWAIT")
public class WaitStepJobConfiguration {

    public static final String JOB = "WAITSTEP";

    /** How the wait is taken; replaced in tests. */
    @NoCobolSource(reason = "Clock seam for tests")
    @FunctionalInterface
    public interface Sleeper {
        void sleep(long millis) throws InterruptedException;
    }

    @Bean
    Job waitStepJob(JclJobs jcl) {
        Wait wait = new Wait(Thread::sleep);
        return jcl.job(JOB)
                .start(jcl.tasklet("WAIT", wait::execute).build())
                .build();
    }

    /** WAIT EXEC PGM=COBSWAIT. */
    @CobolSource(program = "COBSWAIT")
    static final class Wait {
        private final Sleeper sleeper;

        Wait(Sleeper sleeper) {
            this.sleeper = sleeper;
        }

        @CobolSource(program = "MVSWAIT", note = "COBSWAIT: ACCEPT PARM-VALUE FROM SYSIN, MOVE, CALL 'MVSWAIT'")
        RepeatStatus execute(StepContribution contribution, ChunkContext context) throws InterruptedException {
            String sysin = contribution.getStepExecution().getJobParameters().getString(BatchCommandLine.SYSIN);
            if (sysin == null) {
                throw BatchAbendException.cee3abd(999, "COBSWAIT", "", "SYSIN is not bound (pass --sysin=path)");
            }
            sleeper.sleep(centiseconds(JobFiles.read(BatchCommandLine.SYSIN, Path.of(sysin))) * 10);
            return RepeatStatus.FINISHED;
        }
    }

    /** {@code ACCEPT PARM-VALUE FROM SYSIN} (first card, columns 1-8) and {@code MOVE PARM-VALUE TO MVSWAIT-TIME}. */
    @CobolSource(program = "MVSWAIT")
    static long centiseconds(byte[] sysin) {
        String card = new String(Arrays.copyOf(sysin, Math.min(8, sysin.length)), StandardCharsets.ISO_8859_1);
        if (card.length() < 8 || !card.chars().allMatch(c -> c >= '0' && c <= '9')) {
            throw BatchAbendException.cee3abd(999, "COBSWAIT", "",
                    "SYSIN columns 1-8 must be the wait in hundredths of a second: '" + card + "'");
        }
        return Long.parseLong(card);
    }
}
