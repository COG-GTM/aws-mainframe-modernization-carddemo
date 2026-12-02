package com.carddemo.batch.tranbkp;

import com.carddemo.batch.framework.GdgCatalog;
import com.carddemo.batch.framework.Idcams;
import com.carddemo.batch.framework.JclJobs;
import com.carddemo.batch.framework.RecordFormat;
import com.carddemo.batch.framework.ReturnCode;
import com.carddemo.batch.utility.DatasetOutput;
import com.carddemo.batch.utility.SystemOfRecord;
import com.carddemo.common.traceability.CobolSource;
import com.carddemo.dataloader.Datasets;
import java.io.ByteArrayOutputStream;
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
 * <li>STEP05R (PROC REPROC): REPRO FILEIN, the transaction KSDS of record ({@code transaction.transactions}, LRECL
 * 350), in key order to FILEOUT, TRANSACT.BKUP(+1) (RECFM=FB, LRECL 350). An empty KSDS copies nothing and ends RC 4,
 * as REPRO does.</li>
 * <li>STEP05 (IDCAMS DELETE CLUSTER and ALTERNATEINDEX, {@code IF MAXCC LE 08 THEN SET MAXCC = 0}): every row
 * of {@code transaction.transactions} is deleted. The AIX (TRANIDX) is the transaction-service {@code proc_ts} index
 * and goes with its rows. Unload and delete are one transaction-service call (architecture.md §11.1), made by
 * STEP05R, so a posting lands either in the backup or in the emptied table.</li>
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
    Job tranBkpJob(JclJobs jcl, Idcams idcams, GdgCatalog catalog, SystemOfRecord tables) {
        return jcl.job(JOB)
                .start(jcl.tasklet("STEP05R", (contribution, context) ->
                        backup(contribution, catalog, tables)).build())
                .next(idcams.noOp("STEP05", "DELETE AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS CLUSTER",
                        "transaction-service unload-and-reset in STEP05R (architecture.md §11.1)"))
                .next(idcams.noOp("STEP10", "DEFINE CLUSTER AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS",
                        "Flyway: transaction-service V2__transaction_vsam_tables.sql"))
                .build();
    }

    /**
     * STEP05R: REPROC's {@code REPRO INFILE(FILEIN) OUTFILE(FILEOUT)}. FILEIN is the transaction KSDS of record,
     * {@code transaction.transactions}, unloaded in key order; an empty KSDS is RC 4 as REPRO of no records.
     */
    @CobolSource(program = "TRANBKP", note = "STEP05R PROC REPROC")
    static RepeatStatus backup(StepContribution contribution, GdgCatalog catalog, SystemOfRecord tables) {
        var step = contribution.getStepExecution();
        List<byte[]> records = tables.unloadAndReset(Datasets.TRANSACTIONS);
        ByteArrayOutputStream out = new ByteArrayOutputStream();
        records.forEach(r -> out.writeBytes(RecordFormat.FB.encode(r, LRECL)));
        try {
            DatasetOutput.write(catalog, step, "FILEOUT", BACKUP, out.toByteArray());
        } catch (RuntimeException e) {
            // the rows are only in memory now: put them back before failing the step
            tables.load(Datasets.TRANSACTIONS, records);
            throw e;
        }
        contribution.incrementWriteCount(records.size());
        if (records.isEmpty()) {
            ReturnCode.set(contribution, ReturnCode.WARNING);
        }
        return RepeatStatus.FINISHED;
    }
}
