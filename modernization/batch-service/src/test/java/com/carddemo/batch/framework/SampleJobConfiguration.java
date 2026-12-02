package com.carddemo.batch.framework;

import java.util.regex.Matcher;
import java.util.regex.Pattern;
import org.springframework.batch.core.configuration.annotation.StepScope;
import org.springframework.batch.core.job.Job;
import org.springframework.batch.core.step.Step;
import org.springframework.batch.core.step.StepContribution;
import org.springframework.batch.core.scope.context.ChunkContext;
import org.springframework.batch.infrastructure.repeat.RepeatStatus;
import org.springframework.boot.test.context.TestConfiguration;
import org.springframework.context.annotation.Bean;
import org.springframework.jdbc.core.JdbcTemplate;

/**
 * Sample job {@code SAMPLEJB} built only from the framework, shaped like TRANREPT/PRTCATBL:
 * <pre>
 * STEP05 IDCAMS DELETE/DEFINE work cluster          (truncate)
 * STEP10 copy  SYSUT1 -> CARDDEMO.SAMPLE.BKUP(+1)    (chunk 3; flag 'A' calls CEE3ABD 999, 'X' throws)
 * STEP15 IDCAMS REPRO BKUP(+1) -> work cluster       (RC 4 when empty)
 * STEP20 program: SYSIN 'ABEND=nnnn' abends, PARM 'RC=nnnn' sets RETURN-CODE
 * </pre>
 */
@TestConfiguration(proxyBeanMethods = false)
class SampleJobConfiguration {

    static final String JOB = "SAMPLEJB";
    static final String BASE = "CARDDEMO.SAMPLE.BKUP";
    static final String WORK = "CARDDEMO.SAMPLE.WORK";
    static final int LRECL = 10;
    static final int CHUNK = 3;
    private static final Pattern RC = Pattern.compile("RC=(\\d{4})");
    private static final Pattern ABEND = Pattern.compile("ABEND=(\\d{4})");

    @Bean
    @StepScope
    GenerationOutput sampleSysut2(GdgCatalog catalog) {
        return new GenerationOutput(catalog, BASE, "SYSUT2");
    }

    @Bean
    @StepScope
    DatasetReader sampleSysut1(DatasetResolver resolver) {
        return new DatasetReader("SYSUT1", null, RecordFormat.FB, LRECL, resolver);
    }

    /** A flow job, so default {@code next()} transitions are exercised with the RC-carrying steps. */
    @Bean
    Job sampleJob(JclJobs jcl, Idcams idcams, JdbcTemplate jdbc, GenerationOutput sampleSysut2,
                  DatasetReader sampleSysut1) {
        ClusterStore work = new JdbcWorkDataset(jdbc, WORK);
        GenerationOutput sysut2 = sampleSysut2;
        Step copy = jcl.<byte[], byte[]>chunk("STEP10", CHUNK)
                .reader(sampleSysut1)
                .processor(SampleJobConfiguration::validate)
                .writer(sysut2::write)
                .stream(sysut2)
                .listener(sysut2)
                .build();
        return jcl.job(JOB)
                .validator(jcl.requiredDds("SYSUT1"))
                .flow(idcams.deleteDefine("STEP05", work))
                .next(copy)
                .next(idcams.repro("STEP15", "INFILE", BASE + "(+1)", RecordFormat.FB, LRECL, work))
                .next(jcl.tasklet("STEP20", SampleJobConfiguration::finish).build())
                .end()
                .build();
    }

    static byte[] validate(byte[] record) {
        if (record[5] == 'A') {
            throw BatchAbendException.cee3abd(999, "SAMPLEJB", "1000-VALIDATE", "record " + new String(record, 0, 5));
        }
        if (record[5] == 'X') {
            throw new IllegalStateException("unexpected record " + new String(record, 0, 5));
        }
        return record;
    }

    static RepeatStatus finish(StepContribution contribution, ChunkContext context) {
        var parameters = contribution.getStepExecution().getJobParameters();
        Matcher abend = ABEND.matcher(parameters.getString(BatchCommandLine.SYSIN, ""));
        if (abend.find()) {
            throw BatchAbendException.cee3abd(Integer.parseInt(abend.group(1)), "SAMPLEJB", "9000-FINISH");
        }
        Matcher rc = RC.matcher(parameters.getString(BatchCommandLine.PARM, "RC=0000"));
        ReturnCode.set(contribution, rc.find() ? Integer.parseInt(rc.group(1)) : ReturnCode.NORMAL);
        return RepeatStatus.FINISHED;
    }
}
