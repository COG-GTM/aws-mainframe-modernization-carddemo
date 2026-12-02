package com.carddemo.batch.readxref;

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
 * Job {@code READXREF} (app/jcl/READXREF.jcl): STEP05 runs CBACT03C, which lists the card cross-reference: every record of the XREFFILE KSDS
 * (LRECL 50, key 0-16) DISPLAYed to SYSOUT in key order. XREFFILE is the KSDS unload ({@code --dd=XREFFILE=...}); the
 * DISPLAY lines go to the log and, with {@code --dd=SYSOUT=...}, to that file.
 */
@Configuration(proxyBeanMethods = false)
@CobolSource(program = "READXREF")
@CobolSource(program = "CBACT03C")
public class ReadXrefJobConfiguration {

    public static final String JOB = "READXREF";
    static final KsdsListing CBACT03C = new KsdsListing("CBACT03C", "XREFFILE", 50, 16, "ERROR OPENING XREFFILE", "ERROR READING XREFFILE", "9999-ABEND-PROGRAM", "0000-XREFFILE-OPEN", "1000-XREFFILE-GET-NEXT", true);

    @Bean
    Job readxrefJob(JclJobs jcl, DatasetResolver resolver) {
        Step05 step05 = new Step05(resolver);
        return jcl.job(JOB)
                .validator(jcl.requiredDds("XREFFILE"))
                .start(jcl.tasklet("STEP05", step05::execute).build())
                .build();
    }

    /** STEP05 EXEC PGM=CBACT03C. */
    @CobolSource(program = "CBACT03C")
    static final class Step05 {
        private final DatasetResolver resolver;

        Step05(DatasetResolver resolver) {
            this.resolver = resolver;
        }

        @CobolSource(program = "CBACT03C", paragraph = "0000-XREFFILE-OPEN",
                note = "PROCEDURE DIVISION main line: open, GET-NEXT/DISPLAY loop, close")
        RepeatStatus execute(StepContribution contribution, ChunkContext context) {
            return CBACT03C.execute(contribution, resolver);
        }
    }
}
