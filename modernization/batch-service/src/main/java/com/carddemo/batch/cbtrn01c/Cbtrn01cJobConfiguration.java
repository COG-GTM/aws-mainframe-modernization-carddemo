package com.carddemo.batch.cbtrn01c;

import com.carddemo.batch.framework.BatchAbendException;
import com.carddemo.batch.framework.DatasetResolver;
import com.carddemo.batch.framework.JclJobs;
import com.carddemo.batch.framework.RecordFormat;
import com.carddemo.batch.posttran.DatasetFiles;
import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.cobol.record.FixedLengthFile;
import com.carddemo.common.traceability.CobolSource;
import java.io.ByteArrayOutputStream;
import java.nio.charset.Charset;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.function.Supplier;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.batch.core.job.Job;
import org.springframework.batch.core.job.parameters.InvalidJobParametersException;
import org.springframework.batch.core.job.parameters.JobParameters;
import org.springframework.batch.core.scope.context.ChunkContext;
import org.springframework.batch.core.step.StepContribution;
import org.springframework.batch.core.step.StepExecution;
import org.springframework.batch.infrastructure.repeat.RepeatStatus;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

/**
 * Job {@code CBTRN01C}: CBTRN01C has no JCL member (CLI only, architecture section 11). It reads DALYTRAN (RECFM=F,
 * 350) and looks up each card in XREFFILE and its account in ACCTFILE, writing only DISPLAY lines: to the log and,
 * when {@code --dd=SYSOUT=} is bound, to that file (one line each, in the code page of the input). The clusters are
 * bound as their unloads ({@code --param=CODEPAGE=ASCII}, line sequential, or {@code EBCDIC}, RECFM=F). CBTRN01C
 * also opens CUSTFILE, CARDFILE and TRANFILE INPUT without reading them: when bound they must be readable files.
 */
@Configuration(proxyBeanMethods = false)
@CobolSource(program = "CBTRN01C")
public class Cbtrn01cJobConfiguration {

    public static final String JOB = "CBTRN01C";
    public static final String CODEPAGE = "CODEPAGE";
    static final List<String> OPENED_ONLY = List.of("CUSTFILE", "CARDFILE", "TRANFILE");

    @Bean
    Job cbtrn01cJob(JclJobs jcl, DatasetResolver resolver) {
        return jcl.job(JOB)
                .validator(parameters -> {
                    jcl.requiredDds("DALYTRAN", "XREFFILE", "ACCTFILE").validate(parameters);
                    try {
                        codePage(parameters);
                    } catch (IllegalArgumentException e) {
                        throw new InvalidJobParametersException(CODEPAGE + " must be ASCII or EBCDIC: "
                                + parameters.getString(CODEPAGE));
                    }
                })
                .start(jcl.tasklet("STEP01", new Step01(resolver)::execute).build())
                .build();
    }

    static CodePage codePage(JobParameters parameters) {
        return CodePage.valueOf(parameters.getString(CODEPAGE, "ASCII").toUpperCase(Locale.ROOT));
    }

    /** EXEC PGM=CBTRN01C. */
    @CobolSource(program = "CBTRN01C")
    static final class Step01 {

        private static final Logger log = LoggerFactory.getLogger(Step01.class);
        private final DatasetResolver resolver;

        Step01(DatasetResolver resolver) {
            this.resolver = resolver;
        }

        @CobolSource(program = "CBTRN01C", paragraph = "MAIN-PARA",
                note = "0000-0500 opens, the PERFORM UNTIL END-OF-DAILY-TRANS-FILE loop and 9000-9500 closes")
        RepeatStatus execute(StepContribution contribution, ChunkContext context) {
            StepExecution step = contribution.getStepExecution();
            CodePage codePage = codePage(step.getJobParameters());
            RecordFormat ksds = codePage == CodePage.ASCII ? RecordFormat.LS : RecordFormat.FB;
            Map<String, Path> dds = new LinkedHashMap<>();
            for (String dd : List.of("DALYTRAN", "XREFFILE", "ACCTFILE")) {
                dds.put(dd, resolver.resolve(step, dd, null));
            }
            for (String dd : OPENED_ONLY) {
                if (step.getJobParameters().getString("DD." + dd) == null) {
                    throw BatchAbendException.cee3abd(999, "CBTRN01C", "0100-CUSTFILE-OPEN",
                            "ERROR OPENING " + dd + ": DD." + dd + " is not bound");
                }
                Path path = resolver.resolve(step, dd, null);
                if (!Files.isRegularFile(path) || !Files.isReadable(path)) {
                    throw BatchAbendException.cee3abd(999, "CBTRN01C", "0100-CUSTFILE-OPEN",
                            "ERROR OPENING " + dd + ": " + path);
                }
                dds.put(dd, path);
            }
            Path sysoutDd = step.getJobParameters().getString("DD.SYSOUT") == null ? null
                    : resolver.resolve(step, "SYSOUT", null);
            if (sysoutDd != null) {
                Map<String, Path> all = new LinkedHashMap<>(dds);
                all.put("SYSOUT", sysoutDd);
                DatasetFiles.checkDistinct(all);
            }
            List<byte[]> dalytran = abendOnFailure("0000-DALYTRAN-OPEN", () -> FixedLengthFile.split(
                    DatasetFiles.read("DALYTRAN", dds.get("DALYTRAN")), DailyTranValidation.DALYTRAN_LENGTH));
            List<byte[]> xref = abendOnFailure("0200-XREFFILE-OPEN", () -> ksds.read(
                    DatasetFiles.read("XREFFILE", dds.get("XREFFILE")), DailyTranValidation.XREF_LENGTH));
            List<byte[]> accounts = abendOnFailure("0400-ACCTFILE-OPEN", () -> ksds.read(
                    DatasetFiles.read("ACCTFILE", dds.get("ACCTFILE")), DailyTranValidation.ACCOUNT_LENGTH));
            List<String> lines = new DailyTranValidation(codePage, xref, accounts).run(dalytran);
            log.info("CBTRN01C validated {} DALYTRAN records, {} SYSOUT lines", dalytran.size(), lines.size());
            dalytran.forEach(record -> contribution.incrementReadCount());
            if (sysoutDd != null) {
                Charset charset = codePage.charset();
                ByteArrayOutputStream out = new ByteArrayOutputStream();
                lines.forEach(line -> out.writeBytes((line + "\n").getBytes(charset)));
                abendOnFailure("MAIN-PARA", () -> {
                    DatasetFiles.write(sysoutDd, out.toByteArray());
                    return null;
                });
            }
            return RepeatStatus.FINISHED;
        }

        /** A failed file operation PERFORMs Z-ABEND-PROGRAM: MOVE 999 TO ABCODE, CALL 'CEE3ABD'. */
        @CobolSource(program = "CBTRN01C", paragraph = "Z-ABEND-PROGRAM")
        private static <T> T abendOnFailure(String paragraph, Supplier<T> operation) {
            try {
                return operation.get();
            } catch (BatchAbendException e) {
                throw e;
            } catch (RuntimeException e) {
                throw new BatchAbendException(999, "CBTRN01C", paragraph, e.getMessage(), e);
            }
        }
    }
}
