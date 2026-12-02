package com.carddemo.batch.creastmt;

import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.batch.framework.DatasetResolver;
import com.carddemo.batch.framework.GdgCatalog;
import com.carddemo.batch.framework.Idcams;
import com.carddemo.batch.framework.JclJobs;
import com.carddemo.batch.framework.JdbcWorkDataset;
import com.carddemo.batch.framework.RecordFormat;
import com.carddemo.batch.framework.ReturnCode;
import com.carddemo.batch.tranrept.TranReptDatasets;
import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.traceability.CobolSource;
import java.util.List;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.batch.core.job.Job;
import org.springframework.batch.core.job.parameters.InvalidJobParametersException;
import org.springframework.batch.core.job.parameters.JobParameters;
import org.springframework.batch.core.step.StepContribution;
import org.springframework.batch.core.step.StepExecution;
import org.springframework.batch.infrastructure.repeat.RepeatStatus;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.jdbc.core.JdbcTemplate;

/**
 * Job {@code CREASTMT} (app/jcl/CREASTMT.JCL):
 * <pre>
 * DELDEF01 IDCAMS   DELETE/DEFINE TRXFL.VSAM.KSDS               -> work dataset truncated
 * STEP010  SORT     TRANSACT by card, tran id + OUTREC -> TRXFL.SEQ   (DD SORTOUT)
 * STEP020  IDCAMS   REPRO TRXFL.SEQ -> TRXFL.VSAM.KSDS          (work dataset, key order = load order)
 * STEP030  IEFBR14  delete the previous STATEMNT.PS / STATEMNT.HTML (the new outputs replace them)
 * STEP040  CBSTM03A + CBSTM03B -> STMTFILE (FB 80), HTMLFILE (FB 100)
 * </pre>
 * STEP020..STEP040 carry {@code COND=(0,NE)}: they run only while every earlier step ended RC 0, so an empty TRANSACT
 * (REPRO RC 4) produces no statements, as on z/OS.
 */
@Configuration(proxyBeanMethods = false)
@CobolSource(program = "CREASTMT")
public class CreaStmtJobConfiguration {

    private static final Logger log = LoggerFactory.getLogger(CreaStmtJobConfiguration.class);

    static final String JOB = "CREASTMT";
    static final String TRXFL_SEQ = "AWS.M2.CARDDEMO.TRXFL.SEQ";
    static final String TRXFL_KSDS = "AWS.M2.CARDDEMO.TRXFL.VSAM.KSDS";

    @Bean
    JdbcWorkDataset creastmtTrxfl(JdbcTemplate jdbc) {
        return new JdbcWorkDataset(jdbc, TRXFL_KSDS);
    }

    @Bean
    Job creastmtJob(JclJobs jcl, Idcams idcams, DatasetResolver resolver, GdgCatalog catalog,
                    JdbcWorkDataset creastmtTrxfl) {
        TranReptDatasets datasets = new TranReptDatasets(resolver, catalog);
        return jcl.job(JOB)
                .validator(CreaStmtJobConfiguration::validate)
                .start(idcams.deleteDefine("DELDEF01", creastmtTrxfl))
                .next(jcl.tasklet("STEP010", (contribution, context) -> sort(datasets, contribution)).build())
                .next(idcams.repro("STEP020", "SORTOUT", TRXFL_SEQ, RecordFormat.FB, CreaStmtSort.LRECL,
                        creastmtTrxfl))
                .next(jcl.tasklet("STEP030", (contribution, context) -> deleteStatements(datasets, contribution))
                        .build())
                .next(jcl.tasklet("STEP040", (contribution, context) ->
                        statements(datasets, creastmtTrxfl, contribution)).build())
                .build();
    }

    static void validate(JobParameters parameters) throws InvalidJobParametersException {
        for (String dd : List.of("TRANSACT", "XREFFILE", "CUSTFILE", "ACCTFILE", "STMTFILE", "HTMLFILE")) {
            if (parameters.getString(BatchCommandLine.DD_PREFIX + dd) == null) {
                throw new InvalidJobParametersException("DD " + dd + " is not bound (pass --dd=" + dd + "=...)");
            }
        }
        try {
            TranReptDatasets.codePage(parameters);
        } catch (IllegalArgumentException e) {
            throw new InvalidJobParametersException(TranReptDatasets.CODEPAGE + " must be ASCII or EBCDIC: "
                    + parameters.getString(TranReptDatasets.CODEPAGE));
        }
    }

    @CobolSource(program = "CREASTMT", note = "STEP010: SORTIN=TRANSACT SORTOUT=TRXFL.SEQ")
    static RepeatStatus sort(TranReptDatasets datasets, StepContribution contribution) {
        StepExecution step = contribution.getStepExecution();
        CodePage codePage = TranReptDatasets.codePage(step.getJobParameters());
        List<byte[]> in = datasets.read(step, "TRANSACT", null, TranReptDatasets.ksdsFormat(codePage),
                CreaStmtSort.LRECL);
        datasets.write(step, "SORTOUT", TRXFL_SEQ, CreaStmtSort.sort(in, codePage.encode(" ")[0]),
                CreaStmtSort.LRECL);
        return RepeatStatus.FINISHED;
    }

    @CobolSource(program = "CREASTMT", note = "STEP030: IEFBR14 HTMLFILE/STMTFILE DISP=(MOD,DELETE),COND=(0,NE)")
    static RepeatStatus deleteStatements(TranReptDatasets datasets, StepContribution contribution) {
        StepExecution step = contribution.getStepExecution();
        if (priorReturnCode(step) != ReturnCode.NORMAL) {
            return RepeatStatus.FINISHED;
        }
        datasets.delete(step, "HTMLFILE", null);
        datasets.delete(step, "STMTFILE", null);
        return RepeatStatus.FINISHED;
    }

    private static int priorReturnCode(StepExecution step) {
        return step.getJobExecution().getStepExecutions().stream().filter(s -> s != step)
                .mapToInt(ReturnCode::of).max().orElse(ReturnCode.NORMAL);
    }

    @CobolSource(program = "CBSTM03A", paragraph = "0000-START", note = "STEP040 EXEC PGM=CBSTM03A,COND=(0,NE)")
    static RepeatStatus statements(TranReptDatasets datasets, JdbcWorkDataset trxfl, StepContribution contribution) {
        StepExecution step = contribution.getStepExecution();
        int priorRc = priorReturnCode(step);
        if (priorRc != ReturnCode.NORMAL) {
            log.info("CREASTMT STEP040 bypassed: COND=(0,NE) with RC={}", priorRc);
            return RepeatStatus.FINISHED;
        }
        CodePage codePage = TranReptDatasets.codePage(step.getJobParameters());
        RecordFormat ksds = TranReptDatasets.ksdsFormat(codePage);
        CustomerStatements statements = new CustomerStatements().run(
                StatementFiles.sequential(trxfl.unload(), codePage),
                StatementFiles.sequential(datasets.read(step, "XREFFILE", null, ksds, 50), codePage),
                StatementFiles.keyed(datasets.read(step, "CUSTFILE", null, ksds, 500), codePage, 9),
                StatementFiles.keyed(datasets.read(step, "ACCTFILE", null, ksds, 300), codePage, 11));
        datasets.write(step, "STMTFILE", null, statements.statements().stream().map(codePage::encode).toList(),
                CustomerStatements.STMT_LRECL);
        datasets.write(step, "HTMLFILE", null, statements.htmlStatements().stream().map(codePage::encode).toList(),
                CustomerStatements.HTML_LRECL);
        return RepeatStatus.FINISHED;
    }
}
