package com.carddemo.batch.combtran;

import com.carddemo.batch.framework.DatasetResolver;
import com.carddemo.batch.framework.GdgCatalog;
import com.carddemo.batch.framework.JclJobs;
import com.carddemo.batch.framework.RecordFormat;
import com.carddemo.batch.framework.ReturnCode;
import com.carddemo.batch.utility.DatasetOutput;
import com.carddemo.batch.utility.JobFiles;
import com.carddemo.batch.utility.KsdsImage;
import com.carddemo.common.traceability.CobolSource;
import java.io.ByteArrayOutputStream;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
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
 * keep their input order) to SORTOUT, TRANSACT.COMBINED(+1).</li>
 * <li>STEP10 (IDCAMS {@code REPRO INFILE(TRANSACT) OUTFILE(TRANVSAM)}): TRANSACT, the combined generation, is
 * loaded into TRANVSAM, the TRANSACT.VSAM.KSDS unload (line sequential). As REPRO into a KSDS without REPLACE, a
 * record whose key is already present is not loaded and the step ends RC 8.</li>
 * </ul>
 */
@Configuration(proxyBeanMethods = false)
@CobolSource(program = "COMBTRAN")
public class CombTranJobConfiguration {

    public static final String JOB = "COMBTRAN";
    public static final String BACKUP = "AWS.M2.CARDDEMO.TRANSACT.BKUP(0)";
    public static final String SYSTRAN = "AWS.M2.CARDDEMO.SYSTRAN(0)";
    public static final String COMBINED = "AWS.M2.CARDDEMO.TRANSACT.COMBINED(+1)";
    static final int LRECL = 350;
    static final int KEY = 16;
    private static final Logger log = LoggerFactory.getLogger(CombTranJobConfiguration.class);

    @Bean
    Job combTranJob(JclJobs jcl, DatasetResolver resolver, GdgCatalog catalog) {
        return jcl.job(JOB)
                .validator(jcl.requiredDds("TRANVSAM"))
                .start(jcl.tasklet("STEP05R", (contribution, context) -> sort(contribution, resolver, catalog))
                        .build())
                .next(jcl.tasklet("STEP10", (contribution, context) -> repro(contribution, resolver)).build())
                .build();
    }

    /** STEP05R: {@code SORT FIELDS=(TRAN-ID,A)}. */
    @CobolSource(program = "COMBTRAN")
    static RepeatStatus sort(StepContribution contribution, DatasetResolver resolver, GdgCatalog catalog) {
        var step = contribution.getStepExecution();
        List<byte[]> records = new ArrayList<>();
        for (var dd : Map.of("SORTIN", BACKUP, "SORTIN2", SYSTRAN).entrySet().stream()
                .sorted(Map.Entry.comparingByKey()).toList()) {
            Path path = resolver.resolve(step, dd.getKey(), dd.getValue());
            records.addAll(RecordFormat.FB.read(JobFiles.read(dd.getKey(), path), LRECL));
        }
        List<byte[]> sorted = KsdsImage.keyOrder(records, 0, KEY);
        ByteArrayOutputStream out = new ByteArrayOutputStream();
        sorted.forEach(out::writeBytes);
        DatasetOutput.write(catalog, step, "SORTOUT", COMBINED, out.toByteArray());
        contribution.incrementWriteCount(sorted.size());
        return RepeatStatus.FINISHED;
    }

    /** STEP10: {@code REPRO INFILE(TRANSACT) OUTFILE(TRANVSAM)}. */
    @CobolSource(program = "COMBTRAN")
    static RepeatStatus repro(StepContribution contribution, DatasetResolver resolver) {
        var step = contribution.getStepExecution();
        Path input = resolver.resolve(step, "TRANSACT", COMBINED);
        Path tranvsam = resolver.resolve(step, "TRANVSAM", null);
        Map<String, byte[]> ksds = new TreeMap<>();
        for (byte[] record : KsdsImage.read(JobFiles.read("TRANVSAM", tranvsam), LRECL, KEY)) {
            ksds.put(key(record), record);
        }
        int duplicates = 0;
        for (byte[] record : RecordFormat.FB.read(JobFiles.read("TRANSACT", input), LRECL)) {
            if (ksds.putIfAbsent(key(record), record) != null) {
                duplicates++;
                log.warn("COMBTRAN STEP10 REPRO: duplicate key {} not loaded", key(record).stripTrailing());
            } else {
                contribution.incrementWriteCount(1);
            }
        }
        ByteArrayOutputStream out = new ByteArrayOutputStream();
        ksds.values().forEach(r -> out.writeBytes(RecordFormat.LS.encode(r, LRECL)));
        JobFiles.write(tranvsam, out.toByteArray());
        if (duplicates > 0) {
            ReturnCode.set(contribution, ReturnCode.ERROR);
        }
        return RepeatStatus.FINISHED;
    }

    /** The key as ISO-8859-1 text: its natural order is the unsigned byte order of the KSDS key. */
    private static String key(byte[] record) {
        return new String(Arrays.copyOf(record, KEY), java.nio.charset.StandardCharsets.ISO_8859_1);
    }
}
