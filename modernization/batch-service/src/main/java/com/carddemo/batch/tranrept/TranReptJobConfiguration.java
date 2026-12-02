package com.carddemo.batch.tranrept;

import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.batch.framework.DatasetReader;
import com.carddemo.batch.framework.DatasetResolver;
import com.carddemo.batch.framework.GdgCatalog;
import com.carddemo.batch.framework.GenerationOutput;
import com.carddemo.batch.framework.JclJobs;
import com.carddemo.batch.framework.RecordFormat;
import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.traceability.CobolSource;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;
import org.springframework.batch.core.configuration.annotation.StepScope;
import org.springframework.batch.core.job.Job;
import org.springframework.batch.core.job.parameters.InvalidJobParametersException;
import org.springframework.batch.core.job.parameters.JobParameters;
import org.springframework.batch.core.scope.context.ChunkContext;
import org.springframework.batch.core.step.StepContribution;
import org.springframework.batch.core.step.StepExecution;
import org.springframework.batch.infrastructure.repeat.RepeatStatus;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

/**
 * Job {@code TRANREPT} (app/jcl/TRANREPT.jcl):
 * <pre>
 * STEP05R      REPROC  TRANSACT KSDS -> TRANSACT.BKUP(+1)               (unload, DD FILEOUT)
 * STEP05R-SORT SORT    BKUP(+1) INCLUDE TRAN-PROC-DT in window, by card -> TRANSACT.DALY(+1)   (DD TRANFILE)
 * STEP10R      CBTRN03C TRANFILE + CARDXREF/TRANTYPE/TRANCATG + DATEPARM -> TRANREPT(+1)       (DD TRANREPT)
 * </pre>
 * The two JCL steps named STEP05R (the REPROC unload and the SORT) need distinct Spring step names. The SORT window
 * is the JCL's SYMNAMES {@code PARM-START-DATE}/{@code PARM-END-DATE}, overridable with
 * {@code --param=START-DATE=yyyy-mm-dd --param=END-DATE=yyyy-mm-dd}; CBTRN03C reads its own window from DATEPARM.
 * KSDS inputs are their unloads ({@code --param=CODEPAGE=ASCII} line sequential, the default, or {@code EBCDIC} FB).
 */
@Configuration(proxyBeanMethods = false)
@CobolSource(program = "TRANREPT")
public class TranReptJobConfiguration {

    static final String JOB = "TRANREPT";
    static final String BKUP = "AWS.M2.CARDDEMO.TRANSACT.BKUP";
    static final String DALY = "AWS.M2.CARDDEMO.TRANSACT.DALY";
    static final String REPORT = "AWS.M2.CARDDEMO.TRANREPT";
    public static final String START_DATE = "START-DATE";
    public static final String END_DATE = "END-DATE";
    public static final String DEFAULT_START = "2022-01-01";
    public static final String DEFAULT_END = "2022-07-06";
    private static final Pattern DATE = Pattern.compile("\\d{4}-\\d{2}-\\d{2}");

    @Bean
    @StepScope
    GenerationOutput tranreptFileout(GdgCatalog catalog) {
        return new GenerationOutput(catalog, BKUP, "FILEOUT");
    }

    @Bean
    @StepScope
    @CobolSource(program = "TRANREPT", note = "STEP05R: IDCAMS REPRO INFILE=TRANSACT")
    DatasetReader tranreptTransact(DatasetResolver resolver,
                                   @Value("#{jobParameters['CODEPAGE'] ?: 'ASCII'}") String codePage) {
        return new DatasetReader("TRANSACT", null, TranReptDatasets.ksdsFormat(TranReptDatasets.codePage(codePage)),
                TransactionReport.TRAN_LRECL, resolver);
    }

    @Bean
    Job tranreptJob(JclJobs jcl, DatasetResolver resolver, GdgCatalog catalog, GenerationOutput tranreptFileout,
                    DatasetReader tranreptTransact) {
        TranReptDatasets datasets = new TranReptDatasets(resolver, catalog);
        GenerationOutput fileout = tranreptFileout;
        return jcl.job(JOB)
                .validator(TranReptJobConfiguration::validate)
                .start(jcl.<byte[], byte[]>chunk("STEP05R", 100)
                        .reader(tranreptTransact)
                        .writer(fileout::write)
                        .stream(fileout)
                        .listener(fileout)
                        .listener(TranReptDatasets.reproReturnCode())
                        .build())
                .next(jcl.tasklet("STEP05R-SORT", (contribution, context) -> sort(datasets, contribution)).build())
                .next(jcl.tasklet("STEP10R", (contribution, context) -> report(datasets, contribution)).build())
                .build();
    }

    static void validate(JobParameters parameters) throws InvalidJobParametersException {
        for (String dd : List.of("TRANSACT", "CARDXREF", "TRANTYPE", "TRANCATG", "DATEPARM")) {
            if (parameters.getString(BatchCommandLine.DD_PREFIX + dd) == null) {
                throw new InvalidJobParametersException("DD " + dd + " is not bound (pass --dd=" + dd + "=...)");
            }
        }
        for (String name : List.of(START_DATE, END_DATE)) {
            String value = parameters.getString(name);
            if (value != null && !DATE.matcher(value).matches()) {
                throw new InvalidJobParametersException(name + " must be yyyy-mm-dd: " + value);
            }
        }
        try {
            TranReptDatasets.codePage(parameters);
        } catch (IllegalArgumentException e) {
            throw new InvalidJobParametersException(TranReptDatasets.CODEPAGE + " must be ASCII or EBCDIC: "
                    + parameters.getString(TranReptDatasets.CODEPAGE));
        }
    }

    @CobolSource(program = "TRANREPT", note = "STEP05R: SORT SORTIN=BKUP(+1) SORTOUT=DALY(+1)")
    static RepeatStatus sort(TranReptDatasets datasets, StepContribution contribution) {
        StepExecution step = contribution.getStepExecution();
        JobParameters parameters = step.getJobParameters();
        CodePage codePage = TranReptDatasets.codePage(parameters);
        List<byte[]> in = datasets.read(step, "SORTIN", BKUP + "(+1)", RecordFormat.FB, TransactionReport.TRAN_LRECL);
        List<byte[]> out = TranReptSort.sort(in, parameters.getString(START_DATE, DEFAULT_START),
                parameters.getString(END_DATE, DEFAULT_END), codePage);
        datasets.write(step, "TRANFILE", DALY + "(+1)", out, TransactionReport.TRAN_LRECL);
        return RepeatStatus.FINISHED;
    }

    @CobolSource(program = "CBTRN03C", note = "PROCEDURE DIVISION, STEP10R EXEC PGM=CBTRN03C")
    static RepeatStatus report(TranReptDatasets datasets, StepContribution contribution) {
        StepExecution step = contribution.getStepExecution();
        CodePage codePage = TranReptDatasets.codePage(step.getJobParameters());
        RecordFormat ksds = TranReptDatasets.ksdsFormat(codePage);
        Map<String, String> xref = keyed(datasets.read(step, "CARDXREF", null, ksds, 50), codePage, 16);
        Map<String, String> types = keyed(datasets.read(step, "TRANTYPE", null, ksds, 60), codePage, 2);
        Map<String, String> categories = keyed(datasets.read(step, "TRANCATG", null, ksds, 60), codePage, 6);
        List<byte[]> dateParm = datasets.read(step, "DATEPARM", null, RecordFormat.FB, 80);
        List<String> tranFile = datasets.read(step, "TRANFILE", DALY + "(+1)", RecordFormat.FB,
                TransactionReport.TRAN_LRECL).stream().map(r -> codePage.decode(r, 0, r.length)).toList();
        List<String> lines = new TransactionReport(xref, types, categories)
                .run(dateParm.isEmpty() ? null : codePage.decode(dateParm.get(0), 0, 80), tranFile);
        datasets.write(step, "TRANREPT", REPORT + "(+1)", lines.stream().map(codePage::encode).toList(),
                TransactionReport.REPORT_LRECL);
        return RepeatStatus.FINISHED;
    }

    private static Map<String, String> keyed(List<byte[]> records, CodePage codePage, int keyLength) {
        Map<String, String> byKey = new HashMap<>();
        for (byte[] record : records) {
            String text = codePage.decode(record, 0, record.length);
            byKey.putIfAbsent(text.substring(0, keyLength), text);
        }
        return byKey;
    }
}
