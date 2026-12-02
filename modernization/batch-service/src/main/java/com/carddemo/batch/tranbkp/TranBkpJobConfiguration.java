package com.carddemo.batch.tranbkp;

import com.carddemo.batch.framework.DatasetResolver;
import com.carddemo.batch.framework.GdgCatalog;
import com.carddemo.batch.framework.Idcams;
import com.carddemo.batch.framework.JclJobs;
import com.carddemo.batch.framework.RecordFormat;
import com.carddemo.batch.framework.ReturnCode;
import com.carddemo.batch.utility.DatasetOutput;
import com.carddemo.batch.utility.JobFiles;
import com.carddemo.batch.utility.KsdsImage;
import com.carddemo.common.traceability.CobolSource;
import java.io.ByteArrayOutputStream;
import java.nio.file.Path;
import java.util.List;
import org.springframework.batch.core.job.Job;
import org.springframework.batch.core.scope.context.ChunkContext;
import org.springframework.batch.core.step.StepContribution;
import org.springframework.batch.infrastructure.repeat.RepeatStatus;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

/**
 * Job {@code TRANBKP} (app/jcl/TRANBKP.jcl): back up the transaction KSDS and empty it for the day's postings.
 * <ul>
 * <li>STEP05R (PROC REPROC): REPRO FILEIN, the TRANSACT.VSAM.KSDS unload (line sequential, LRECL 350), in key order
 * to FILEOUT, TRANSACT.BKUP(+1) (RECFM=FB, LRECL 350). An empty KSDS copies nothing and ends RC 4, as REPRO does.</li>
 * <li>STEP05 (IDCAMS DELETE CLUSTER and ALTERNATEINDEX, {@code IF MAXCC LE 08 THEN SET MAXCC = 0}): the FILEIN
 * unload is emptied. The AIX (TRANIDX) is the transaction-service {@code proc_ts} index and goes with its rows.</li>
 * <li>STEP10 (IDCAMS DEFINE CLUSTER, COND=(4,LT)): the cluster's table is defined by Flyway, so there is nothing
 * left to define.</li>
 * </ul>
 */
@Configuration(proxyBeanMethods = false)
@CobolSource(program = "TRANBKP")
@CobolSource(program = "TRANBKP", note = "STEP05R PROC REPROC")
public class TranBkpJobConfiguration {

    public static final String JOB = "TRANBKP";
    public static final String BACKUP = "AWS.M2.CARDDEMO.TRANSACT.BKUP(+1)";
    static final int LRECL = 350;

    @Bean
    Job tranBkpJob(JclJobs jcl, Idcams idcams, DatasetResolver resolver, GdgCatalog catalog) {
        return jcl.job(JOB)
                .validator(jcl.requiredDds("FILEIN"))
                .start(jcl.tasklet("STEP05R", (contribution, context) ->
                        backup(contribution, resolver, catalog)).build())
                .next(jcl.tasklet("STEP05", (contribution, context) -> delete(contribution, resolver)).build())
                .next(idcams.noOp("STEP10", "DEFINE CLUSTER AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS",
                        "Flyway: transaction-service V2__transaction_vsam_tables.sql"))
                .build();
    }

    /** STEP05R: REPROC's {@code REPRO INFILE(FILEIN) OUTFILE(FILEOUT)}. */
    @CobolSource(program = "TRANBKP", note = "STEP05R PROC REPROC")
    static RepeatStatus backup(StepContribution contribution, DatasetResolver resolver, GdgCatalog catalog) {
        var step = contribution.getStepExecution();
        Path filein = resolver.resolve(step, "FILEIN", null);
        List<byte[]> records = KsdsImage.read(JobFiles.read("FILEIN", filein), LRECL, 16);
        ByteArrayOutputStream out = new ByteArrayOutputStream();
        records.forEach(r -> out.writeBytes(RecordFormat.FB.encode(r, LRECL)));
        DatasetOutput.write(catalog, step, "FILEOUT", BACKUP, out.toByteArray());
        contribution.incrementWriteCount(records.size());
        if (records.isEmpty()) {
            ReturnCode.set(contribution, ReturnCode.WARNING);
        }
        return RepeatStatus.FINISHED;
    }

    /** STEP05: {@code DELETE AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS CLUSTER} and its AIX; a missing cluster is RC 0. */
    @CobolSource(program = "TRANBKP")
    static RepeatStatus delete(StepContribution contribution, DatasetResolver resolver) {
        JobFiles.write(resolver.resolve(contribution.getStepExecution(), "FILEIN", null), new byte[0]);
        return RepeatStatus.FINISHED;
    }
}
