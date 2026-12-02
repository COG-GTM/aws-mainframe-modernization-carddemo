package com.carddemo.batch.readacct;

import com.carddemo.batch.framework.DatasetResolver;
import com.carddemo.batch.framework.JclJobs;
import com.carddemo.batch.framework.RecordFormat;
import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.traceability.CobolSource;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Locale;
import org.springframework.batch.core.job.Job;
import org.springframework.batch.core.scope.context.ChunkContext;
import org.springframework.batch.core.step.StepContribution;
import org.springframework.batch.core.step.StepExecution;
import org.springframework.batch.infrastructure.repeat.RepeatStatus;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

/**
 * Job {@code READACCT} (app/jcl/READACCT.jcl): PREDEL deletes the three outputs, STEP05 runs CBACT01C, which reads
 * ACCTFILE in key order and writes OUTFILE (FB 107), ARRYFILE (FB 110) and VBRCFILE (VB, LRECL 84). ACCTFILE is the
 * account KSDS as its unload: {@code --param=CODEPAGE=ASCII} (default, the line-sequential form GnuCOBOL and the s3.4
 * unloader write) or {@code EBCDIC} (RECFM=F, 300). Outputs are written in the same code page; a rerun recreates them.
 */
@Configuration(proxyBeanMethods = false)
@CobolSource(program = "READACCT")
@CobolSource(program = "CBACT01C")
public class ReadAcctJobConfiguration {

    public static final String JOB = "READACCT";
    public static final String CODEPAGE = "CODEPAGE";

    @Bean
    Job readAcctJob(JclJobs jcl, DatasetResolver resolver) {
        return jcl.job(JOB)
                .validator(jcl.requiredDds("ACCTFILE"))
                .start(jcl.tasklet("STEP05", new Step05(resolver)::execute).build())
                .build();
    }

    /** STEP05 EXEC PGM=CBACT01C. */
    @CobolSource(program = "CBACT01C")
    static final class Step05 {

        private final DatasetResolver resolver;

        Step05(DatasetResolver resolver) {
            this.resolver = resolver;
        }

        @CobolSource(program = "CBACT01C", paragraph = "0000-ACCTFILE-OPEN",
                note = "with 2000/3000/4000 opens, the PERFORM UNTIL END-OF-FILE loop and 9000-ACCTFILE-CLOSE")
        RepeatStatus execute(StepContribution contribution, ChunkContext context) {
            StepExecution step = contribution.getStepExecution();
            CodePage codePage = CodePage.valueOf(step.getJobParameters().getString(CODEPAGE, "ASCII")
                    .toUpperCase(Locale.ROOT));
            RecordFormat input = codePage == CodePage.ASCII ? RecordFormat.LS : RecordFormat.FB;
            Path outfile = resolver.resolve(step, "OUTFILE", null);
            Path arryfile = resolver.resolve(step, "ARRYFILE", null);
            Path vbrcfile = resolver.resolve(step, "VBRCFILE", null);
            List<byte[]> accounts = input.read(read(resolver.resolve(step, "ACCTFILE", null)),
                    ReadAcctRecords.ACCOUNT_LENGTH);
            ReadAcctRecords cbact01c = new ReadAcctRecords(codePage);
            ByteArrayOutputStream out = new ByteArrayOutputStream();
            ByteArrayOutputStream array = new ByteArrayOutputStream();
            ByteArrayOutputStream vbrc = new ByteArrayOutputStream();
            long number = 0;
            for (byte[] account : accounts) {
                ReadAcctRecords.Output written = cbact01c.process(account, ++number);
                out.writeBytes(written.out());
                array.writeBytes(written.array());
                vbrc.writeBytes(ReadAcctRecords.variable(written.vb1()));
                vbrc.writeBytes(ReadAcctRecords.variable(written.vb2()));
                contribution.incrementReadCount();
                contribution.incrementWriteCount(3);
            }
            write(outfile, out.toByteArray());
            write(arryfile, array.toByteArray());
            write(vbrcfile, vbrc.toByteArray());
            return RepeatStatus.FINISHED;
        }

        private static byte[] read(Path path) {
            try {
                return Files.readAllBytes(path);
            } catch (IOException e) {
                throw new UncheckedIOException("ACCTFILE " + path, e);
            }
        }

        private static void write(Path path, byte[] bytes) {
            try {
                if (path.getParent() != null) {
                    Files.createDirectories(path.getParent());
                }
                Files.write(path, bytes);
            } catch (IOException e) {
                throw new UncheckedIOException("cannot write " + path, e);
            }
        }
    }
}
