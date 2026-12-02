package com.carddemo.batch.readcust;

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
 * Job {@code READCUST} (app/jcl/READCUST.jcl): STEP05 runs CBCUS01C, which lists the customer master: every record of the CUSTFILE KSDS
 * (LRECL 500, key 0-9) DISPLAYed to SYSOUT in key order. CUSTFILE is the KSDS unload ({@code --dd=CUSTFILE=...}); the
 * DISPLAY lines go to the log and, with {@code --dd=SYSOUT=...}, to that file.
 */
@Configuration(proxyBeanMethods = false)
@CobolSource(program = "READCUST")
@CobolSource(program = "CBCUS01C")
public class ReadCustJobConfiguration {

    public static final String JOB = "READCUST";
    static final KsdsListing CBCUS01C = new KsdsListing("CBCUS01C", "CUSTFILE", 500, 9, "ERROR OPENING CUSTFILE", "ERROR READING CUSTOMER FILE", "Z-ABEND-PROGRAM", "0000-CUSTFILE-OPEN", "1000-CUSTFILE-GET-NEXT", true);

    @Bean
    Job readcustJob(JclJobs jcl, DatasetResolver resolver) {
        Step05 step05 = new Step05(resolver);
        return jcl.job(JOB)
                .validator(jcl.requiredDds("CUSTFILE"))
                .start(jcl.tasklet("STEP05", step05::execute).build())
                .build();
    }

    /** STEP05 EXEC PGM=CBCUS01C. */
    @CobolSource(program = "CBCUS01C")
    static final class Step05 {
        private final DatasetResolver resolver;

        Step05(DatasetResolver resolver) {
            this.resolver = resolver;
        }

        @CobolSource(program = "CBCUS01C", paragraph = "0000-CUSTFILE-OPEN",
                note = "PROCEDURE DIVISION main line: open, GET-NEXT/DISPLAY loop, close")
        RepeatStatus execute(StepContribution contribution, ChunkContext context) {
            return CBCUS01C.execute(contribution, resolver);
        }
    }
}
