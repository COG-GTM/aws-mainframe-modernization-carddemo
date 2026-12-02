package com.carddemo.batch.combtran;

import com.carddemo.batch.framework.DatasetResolver;
import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.batch.framework.GdgCatalog;
import com.carddemo.batch.framework.JclJobs;
import com.carddemo.batch.framework.RecordFormat;
import com.carddemo.batch.framework.ReturnCode;
import com.carddemo.batch.utility.DatasetOutput;
import com.carddemo.batch.utility.JobFiles;
import com.carddemo.batch.utility.KsdsImage;
import com.carddemo.batch.utility.SystemOfRecord;
import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.traceability.CobolSource;
import com.carddemo.dataloader.Datasets;
import java.nio.charset.StandardCharsets;
import java.util.Locale;
import java.io.ByteArrayOutputStream;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.batch.core.job.Job;
import org.springframework.batch.core.step.StepContribution;
import org.springframework.batch.infrastructure.repeat.RepeatStatus;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

/**
 * Job {@code COMBTRAN} (app/jcl/COMBTRAN.jcl): combine the backed-up and the system-generated transactions and
 * reload the transaction KSDS.
 * <ul>
 * <li>STEP05R (SORT FIELDS=(TRAN-ID,A), TRAN-ID 1,16,CH): SORTIN TRANSACT.BKUP(0) concatenated with SORTIN2
 * SYSTRAN(0), both RECFM=FB LRECL 350, sorted on the 16-byte transaction id by byte value (records with equal ids
 * keep their input order) to SORTOUT, TRANSACT.COMBINED(+1). SYSTRAN is read as INTCALC wrote it: in its
 * {@code --param=CODEPAGE} (ASCII, the default, or EBCDIC), translated to ASCII like the backup.</li>
 * <li>STEP10 (IDCAMS {@code REPRO INFILE(TRANSACT) OUTFILE(TRANVSAM)}): TRANSACT, the combined generation, is
 * loaded into TRANVSAM, the transaction KSDS of record: {@code transaction.transactions}, through transaction-service's
 * {@code /internal/v1} bulk load (architecture.md §11.1). As
 * REPRO into a KSDS without REPLACE, a record whose key is already present is not loaded and the step ends RC 8.</li>
 * </ul>
 */
@Configuration(proxyBeanMethods = false)
@CobolSource(program = "COMBTRAN")
public class CombTranJobConfiguration {

    public static final String JOB = "COMBTRAN";
    public static final String BACKUP = "AWS.M2.CARDDEMO.TRANSACT.BKUP(0)";
    public static final String SYSTRAN = "AWS.M2.CARDDEMO.SYSTRAN(0)";
    public static final String COMBINED = "AWS.M2.CARDDEMO.TRANSACT.COMBINED(+1)";
    /** The code page INTCALC wrote SYSTRAN in (its own {@code CODEPAGE} parameter). */
    public static final String CODEPAGE = "CODEPAGE";
    static final int LRECL = 350;
    static final int KEY = 16;
    private static final Logger log = LoggerFactory.getLogger(CombTranJobConfiguration.class);

    @Bean
    Job combTranJob(JclJobs jcl, DatasetResolver resolver, GdgCatalog catalog, SystemOfRecord tables) {
        return jcl.job(JOB)
                .start(jcl.tasklet("STEP05R", (contribution, context) -> sort(contribution, resolver, catalog))
                        .build())
                .next(jcl.tasklet("STEP10", (contribution, context) -> repro(contribution, resolver, tables)).build())
                .build();
    }

    /** STEP05R: {@code SORT FIELDS=(TRAN-ID,A)}. */
    @CobolSource(program = "COMBTRAN")
    static RepeatStatus sort(StepContribution contribution, DatasetResolver resolver, GdgCatalog catalog) {
        var step = contribution.getStepExecution();
        List<byte[]> records = new ArrayList<>();
        CodePage systran = CodePage.valueOf(step.getJobParameters().getString(CODEPAGE, "ASCII")
                .toUpperCase(Locale.ROOT));
        for (var dd : Map.of("SORTIN", BACKUP, "SORTIN2", SYSTRAN).entrySet().stream()
                .sorted(Map.Entry.comparingByKey()).toList()) {
            Path path = resolver.resolve(step, dd.getKey(), dd.getValue());
            for (byte[] record : RecordFormat.FB.read(JobFiles.read(dd.getKey(), path), LRECL)) {
                records.add(dd.getKey().equals("SORTIN2") && systran != CodePage.ASCII
                        ? systran.decode(record, 0, record.length).getBytes(StandardCharsets.ISO_8859_1) : record);
            }
        }
        List<byte[]> sorted = KsdsImage.keyOrder(records, 0, KEY);
        ByteArrayOutputStream out = new ByteArrayOutputStream();
        sorted.forEach(out::writeBytes);
        DatasetOutput.write(catalog, step, "SORTOUT", COMBINED, out.toByteArray());
        contribution.incrementWriteCount(sorted.size());
        return RepeatStatus.FINISHED;
    }

    /**
     * STEP10: {@code REPRO INFILE(TRANSACT) OUTFILE(TRANVSAM)}. TRANVSAM is the transaction KSDS of record, so the
     * combined generation is inserted into {@code transaction.transactions}; a key already there is not loaded and,
     * as REPRO reports duplicate records, gives RC 8; an empty input copies nothing and gives RC 4.
     */
    @CobolSource(program = "COMBTRAN")
    static RepeatStatus repro(StepContribution contribution, DatasetResolver resolver, SystemOfRecord tables) {
        var step = contribution.getStepExecution();
        // with SORTOUT overridden to a file and TRANSACT not bound, STEP10 reads what STEP05R just wrote
        String sortout = step.getJobParameters().getString(BatchCommandLine.DD_PREFIX + "SORTOUT");
        String transact = step.getJobParameters().getString(BatchCommandLine.DD_PREFIX + "TRANSACT");
        Path input = transact == null && sortout != null && !GdgCatalog.isRelativeReference(sortout)
                ? Path.of(sortout) : resolver.resolve(step, "TRANSACT", COMBINED);
        List<byte[]> records = RecordFormat.FB.read(JobFiles.read("TRANSACT", input), LRECL);
        SystemOfRecord.Result result = tables.load(Datasets.TRANSACTIONS, records);
        if (!result.duplicateKeys().isEmpty()) {
            log.warn("COMBTRAN STEP10 REPRO: {} duplicate keys not loaded", result.duplicateKeys().size());
        }
        contribution.incrementWriteCount(result.inserted());
        if (!result.duplicateKeys().isEmpty()) {
            ReturnCode.set(contribution, ReturnCode.ERROR);
        } else if (records.isEmpty()) {
            ReturnCode.set(contribution, ReturnCode.WARNING);
        }
        return RepeatStatus.FINISHED;
    }
}
