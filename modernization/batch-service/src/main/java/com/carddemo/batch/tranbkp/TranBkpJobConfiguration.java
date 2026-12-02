package com.carddemo.batch.tranbkp;

import com.carddemo.batch.framework.GdgCatalog;
import com.carddemo.batch.framework.Generation;
import com.carddemo.batch.framework.Idcams;
import com.carddemo.batch.framework.JclJobs;
import com.carddemo.batch.framework.RecordFormat;
import com.carddemo.batch.framework.ReturnCode;
import com.carddemo.batch.utility.DatasetOutput;
import com.carddemo.batch.utility.JobFiles;
import com.carddemo.batch.utility.SystemOfRecord;
import com.carddemo.common.traceability.CobolSource;
import com.carddemo.dataloader.Datasets;
import java.io.ByteArrayOutputStream;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import org.springframework.batch.core.job.Job;
import org.springframework.batch.core.scope.context.ChunkContext;
import org.springframework.batch.core.step.StepContribution;
import org.springframework.batch.infrastructure.repeat.RepeatStatus;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

/**
 * Job {@code TRANBKP} (app/jcl/TRANBKP.jcl): back up the transaction KSDS and empty it for the day's postings, in the
 * JCL's order.
 * <ul>
 * <li>STEP05R (PROC REPROC): REPRO FILEIN, the transaction KSDS of record ({@code transaction.transactions}, LRECL
 * 350), in key order to FILEOUT, TRANSACT.BKUP(+1) (RECFM=FB, LRECL 350), cataloged only once the write completes.
 * An empty KSDS copies nothing and ends RC 4, as REPRO does. A restart that finds the instance's generation cataloged
 * keeps it and does not unload again.</li>
 * <li>STEP05 (IDCAMS DELETE CLUSTER and ALTERNATEINDEX, {@code IF MAXCC LE 08 THEN SET MAXCC = 0}): deletes from
 * {@code transaction.transactions} exactly the rows in that backup, by key, through transaction-service. A posting
 * stored after the unload survives; a restart after a failed delete reruns only this step against the file STEP05R
 * wrote, whatever FILEOUT is bound to then. The AIX (TRANIDX) is the transaction-service {@code proc_ts} index and goes with its rows.</li>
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
    private static final String FILEOUT = "FILEOUT";
    private static final String BACKUP_WRITTEN = "TRANBKP.STEP05R.FILEOUT";
    private static final String BACKUP_DIGEST = "TRANBKP.STEP05R.SHA256";

    @Bean
    Job tranBkpJob(JclJobs jcl, Idcams idcams, GdgCatalog catalog, SystemOfRecord tables) {
        return jcl.job(JOB)
                .start(jcl.tasklet("STEP05R", (contribution, context) ->
                        backup(contribution, catalog, tables)).build())
                .next(jcl.tasklet("STEP05", (contribution, context) ->
                        delete(contribution, catalog, tables)).build())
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
        String reference = DatasetOutput.reference(step, FILEOUT, BACKUP);
        var cataloged = GdgCatalog.isRelativeReference(reference)
                ? catalog.ownGeneration(base(reference), step.getJobExecution().getJobInstanceId())
                        .filter(g -> g.status() == Generation.Status.CATALOGED)
                : java.util.Optional.<Generation>empty();
        if (cataloged.isPresent()) {
            Path path = cataloged.get().path();
            remember(step, path, JobFiles.read(FILEOUT, path));
            return RepeatStatus.FINISHED;
        }
        List<byte[]> records = tables.unload(Datasets.TRANSACTIONS);
        ByteArrayOutputStream out = new ByteArrayOutputStream();
        records.forEach(r -> out.writeBytes(RecordFormat.FB.encode(r, LRECL)));
        byte[] data = out.toByteArray();
        remember(step, DatasetOutput.write(catalog, step, FILEOUT, BACKUP, data), data);
        contribution.incrementWriteCount(records.size());
        if (records.isEmpty()) {
            ReturnCode.set(contribution, ReturnCode.WARNING);
        }
        return RepeatStatus.FINISHED;
    }

    /**
     * STEP05: IDCAMS {@code DELETE ... CLUSTER}, limited to the rows STEP05R backed up. It reads the file STEP05R
     * wrote, kept in the job's execution context with its SHA-256, so a restart that rebinds FILEOUT still deletes only
     * those rows, and a backup replaced since fails the step before anything is deleted.
     */
    @CobolSource(program = "TRANBKP", note = "STEP05 DELETE CLUSTER, DELETE ALTERNATEINDEX")
    static RepeatStatus delete(StepContribution contribution, GdgCatalog catalog, SystemOfRecord tables) {
        var step = contribution.getStepExecution();
        String written = step.getJobExecution().getExecutionContext().getString(BACKUP_WRITTEN, null);
        if (written == null) {
            throw new IllegalStateException("STEP05R recorded no backup; nothing is deleted");
        }
        Path backup = Path.of(written);
        byte[] data = JobFiles.read(FILEOUT, backup);
        if (!digest(data).equals(step.getJobExecution().getExecutionContext().getString(BACKUP_DIGEST, null))) {
            throw new IllegalStateException("FILEOUT " + backup + " is not the backup STEP05R wrote; nothing is deleted");
        }
        List<byte[]> records = new ArrayList<>(data.length / LRECL);
        for (int at = 0; at + LRECL <= data.length; at += LRECL) {
            records.add(Arrays.copyOfRange(data, at, at + LRECL));
        }
        contribution.incrementWriteCount(records.isEmpty() ? 0 : tables.delete(Datasets.TRANSACTIONS, records));
        return RepeatStatus.FINISHED;
    }

    private static void remember(org.springframework.batch.core.step.StepExecution step, Path backup, byte[] data) {
        var context = step.getJobExecution().getExecutionContext();
        context.putString(BACKUP_WRITTEN, backup.toAbsolutePath().normalize().toString());
        context.putString(BACKUP_DIGEST, digest(data));
    }

    private static String digest(byte[] data) {
        try {
            return java.util.HexFormat.of().formatHex(java.security.MessageDigest.getInstance("SHA-256").digest(data));
        } catch (java.security.NoSuchAlgorithmException e) {
            throw new IllegalStateException(e);
        }
    }

    private static String base(String reference) {
        return reference.substring(0, reference.lastIndexOf('('));
    }
}
