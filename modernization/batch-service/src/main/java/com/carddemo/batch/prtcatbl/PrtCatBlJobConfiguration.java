package com.carddemo.batch.prtcatbl;

import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.batch.framework.DatasetReader;
import com.carddemo.batch.framework.DatasetResolver;
import com.carddemo.batch.framework.GdgCatalog;
import com.carddemo.batch.framework.GenerationOutput;
import com.carddemo.batch.framework.JclJobs;
import com.carddemo.batch.framework.RecordFormat;
import com.carddemo.batch.framework.ReturnCode;
import com.carddemo.batch.tranrept.TranReptDatasets;
import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.traceability.CobolSource;
import java.util.List;
import org.springframework.batch.core.configuration.annotation.StepScope;
import org.springframework.batch.core.job.Job;
import org.springframework.batch.core.job.parameters.InvalidJobParametersException;
import org.springframework.batch.core.job.parameters.JobParameters;
import org.springframework.batch.core.step.StepContribution;
import org.springframework.batch.core.step.StepExecution;
import org.springframework.batch.infrastructure.repeat.RepeatStatus;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

/**
 * Job {@code PRTCATBL} (app/jcl/PRTCATBL.jcl):
 * <pre>
 * DELDEF   IEFBR14  delete TCATBALF.REPT (the new SORTOUT replaces it)
 * STEP05R  REPROC   TCATBALF KSDS -> TCATBALF.BKUP(+1)                 (unload, DD FILEOUT)
 * STEP10R  SORT     BKUP(+1) by account, type, category + OUTREC -> TCATBALF.REPT (DD SORTOUT, FB 40)
 * </pre>
 */
@Configuration(proxyBeanMethods = false)
@CobolSource(program = "PRTCATBL")
public class PrtCatBlJobConfiguration {

    static final String JOB = "PRTCATBL";
    static final String BKUP = "AWS.M2.CARDDEMO.TCATBALF.BKUP";
    static final String REPT = "AWS.M2.CARDDEMO.TCATBALF.REPT";

    @Bean
    @StepScope
    GenerationOutput prtcatblFileout(GdgCatalog catalog) {
        return new GenerationOutput(catalog, BKUP, "FILEOUT");
    }

    @Bean
    @StepScope
    @CobolSource(program = "PRTCATBL", note = "STEP05R: IDCAMS REPRO INFILE=TCATBALF")
    DatasetReader prtcatblTcatbalf(DatasetResolver resolver,
                                   @Value("#{jobParameters['CODEPAGE'] ?: 'ASCII'}") String codePage) {
        return new DatasetReader("TCATBALF", null, TranReptDatasets.ksdsFormat(TranReptDatasets.codePage(codePage)),
                CategoryBalanceSort.IN_LRECL, resolver);
    }

    @Bean
    Job prtcatblJob(JclJobs jcl, DatasetResolver resolver, GdgCatalog catalog, GenerationOutput prtcatblFileout,
                    DatasetReader prtcatblTcatbalf) {
        TranReptDatasets datasets = new TranReptDatasets(resolver, catalog);
        GenerationOutput fileout = prtcatblFileout;
        return jcl.job(JOB)
                .validator(PrtCatBlJobConfiguration::validate)
                .start(jcl.tasklet("DELDEF", (contribution, context) -> deldef(datasets, contribution)).build())
                .next(jcl.<byte[], byte[]>chunk("STEP05R", 100)
                        .reader(prtcatblTcatbalf)
                        .writer(fileout::write)
                        .stream(fileout)
                        .listener(fileout)
                        .listener(TranReptDatasets.reproReturnCode())
                        .build())
                .next(jcl.tasklet("STEP10R", (contribution, context) -> sort(datasets, contribution)).build())
                .build();
    }

    static void validate(JobParameters parameters) throws InvalidJobParametersException {
        if (parameters.getString(BatchCommandLine.DD_PREFIX + "TCATBALF") == null) {
            throw new InvalidJobParametersException("DD TCATBALF is not bound (pass --dd=TCATBALF=...)");
        }
        try {
            TranReptDatasets.codePage(parameters);
        } catch (IllegalArgumentException e) {
            throw new InvalidJobParametersException(TranReptDatasets.CODEPAGE + " must be ASCII or EBCDIC: "
                    + parameters.getString(TranReptDatasets.CODEPAGE));
        }
    }

    @CobolSource(program = "PRTCATBL", note = "DELDEF: IEFBR14 THEFILE DISP=(MOD,DELETE) DSN=TCATBALF.REPT")
    static RepeatStatus deldef(TranReptDatasets datasets, StepContribution contribution) {
        datasets.delete(contribution.getStepExecution(), "SORTOUT", REPT);
        ReturnCode.set(contribution, ReturnCode.NORMAL);
        return RepeatStatus.FINISHED;
    }

    @CobolSource(program = "PRTCATBL", note = "STEP10R: SORT SORTIN=BKUP(+1) SORTOUT=TCATBALF.REPT")
    static RepeatStatus sort(TranReptDatasets datasets, StepContribution contribution) {
        StepExecution step = contribution.getStepExecution();
        CodePage codePage = TranReptDatasets.codePage(step.getJobParameters());
        List<byte[]> in = datasets.read(step, "SORTIN", BKUP + "(+1)", RecordFormat.FB, CategoryBalanceSort.IN_LRECL);
        datasets.write(step, "SORTOUT", REPT, CategoryBalanceSort.sort(in, codePage), CategoryBalanceSort.OUT_LRECL);
        ReturnCode.set(contribution, ReturnCode.NORMAL);
        return RepeatStatus.FINISHED;
    }
}
