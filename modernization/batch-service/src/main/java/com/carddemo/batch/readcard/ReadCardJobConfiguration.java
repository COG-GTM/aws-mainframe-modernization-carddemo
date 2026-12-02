package com.carddemo.batch.readcard;

import com.carddemo.batch.framework.DatasetResolver;
import com.carddemo.batch.framework.JclJobs;
import com.carddemo.batch.utility.KsdsListing;
import com.carddemo.common.traceability.CobolSource;
import org.springframework.batch.core.job.Job;
import org.springframework.batch.core.scope.context.ChunkContext;
import org.springframework.batch.core.step.StepContribution;
import org.springframework.batch.infrastructure.repeat.RepeatStatus;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

/**
 * Job {@code READCARD} (app/jcl/READCARD.jcl): STEP05 runs CBACT02C, which lists the card master: every record of the CARDFILE KSDS
 * (LRECL 150, key 0-16) DISPLAYed to SYSOUT in key order. CARDFILE is the KSDS unload ({@code --dd=CARDFILE=...}); the
 * DISPLAY lines go to the log and, with {@code --dd=SYSOUT=...}, to that file.
 */
@Configuration(proxyBeanMethods = false)
@CobolSource(program = "READCARD")
@CobolSource(program = "CBACT02C")
public class ReadCardJobConfiguration {

    public static final String JOB = "READCARD";
    static final KsdsListing CBACT02C = new KsdsListing("CBACT02C", "CARDFILE", 150, 16, "ERROR OPENING CARDFILE", "ERROR READING CARDFILE", "9999-ABEND-PROGRAM", "0000-CARDFILE-OPEN", "1000-CARDFILE-GET-NEXT", false);

    @Bean
    Job readcardJob(JclJobs jcl, DatasetResolver resolver) {
        Step05 step05 = new Step05(resolver);
        return jcl.job(JOB)
                .validator(jcl.requiredDds("CARDFILE"))
                .start(jcl.tasklet("STEP05", step05::execute).build())
                .build();
    }

    /** STEP05 EXEC PGM=CBACT02C. */
    @CobolSource(program = "CBACT02C")
    static final class Step05 {
        private final DatasetResolver resolver;

        Step05(DatasetResolver resolver) {
            this.resolver = resolver;
        }

        @CobolSource(program = "CBACT02C", paragraph = "0000-CARDFILE-OPEN",
                note = "PROCEDURE DIVISION main line: open, GET-NEXT/DISPLAY loop, close")
        RepeatStatus execute(StepContribution contribution, ChunkContext context) {
            return CBACT02C.execute(contribution, resolver);
        }
    }
}
