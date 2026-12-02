package com.carddemo.batch.readacct;

import com.carddemo.batch.framework.DatasetResolver;
import com.carddemo.batch.framework.JclJobs;
import com.carddemo.batch.framework.RecordFormat;
import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.traceability.CobolSource;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.file.FileAlreadyExistsException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.nio.file.attribute.PosixFilePermissions;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Set;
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
 * unloader write) or {@code EBCDIC} (RECFM=F, 300). Outputs are written in the same code page, owner-only, each through
 * a new file renamed over the DD path (a symlink there is replaced, not followed); no output may share a path with
 * another DD (DISP=NEW).
 */
@Configuration(proxyBeanMethods = false)
@CobolSource(program = "READACCT")
@CobolSource(program = "CBACT01C")
public class ReadAcctJobConfiguration {

    public static final String JOB = "READACCT";
    public static final String CODEPAGE = "CODEPAGE";
    static final List<String> OUTPUTS = List.of("OUTFILE", "ARRYFILE", "VBRCFILE");

    @Bean
    Job readAcctJob(JclJobs jcl, DatasetResolver resolver) {
        return jcl.job(JOB)
                .validator(jcl.requiredDds("ACCTFILE"))
                .start(jcl.tasklet("PREDEL", new Predel(resolver)::execute).build())
                .next(jcl.tasklet("STEP05", new Step05(resolver)::execute).build())
                .build();
    }

    /** PREDEL EXEC PGM=IEFBR14: DD01-DD03 DISP=(MOD,DELETE,DELETE) delete the previous outputs. */
    @CobolSource(program = "READACCT")
    static final class Predel {

        private final DatasetResolver resolver;

        Predel(DatasetResolver resolver) {
            this.resolver = resolver;
        }

        @CobolSource(program = "READACCT", note = "PREDEL IEFBR14")
        RepeatStatus execute(StepContribution contribution, ChunkContext context) {
            StepExecution step = contribution.getStepExecution();
            Set<Path> paths = new HashSet<>();
            paths.add(normalized(resolver.resolve(step, "ACCTFILE", null)));
            for (String dd : OUTPUTS) {
                Path path = resolver.resolve(step, dd, null);
                if (!paths.add(normalized(path))) {
                    throw new IllegalStateException("DD " + dd + " names the same dataset as another DD: " + path);
                }
                try {
                    Files.deleteIfExists(path);
                } catch (IOException e) {
                    throw new UncheckedIOException("cannot delete " + path, e);
                }
            }
            return RepeatStatus.FINISHED;
        }

        /** The file the path names: symlinks resolved for the file or, when it does not exist yet, its directory. */
        private static Path normalized(Path path) {
            Path absolute = path.toAbsolutePath().normalize();
            try {
                if (Files.exists(absolute)) {
                    return absolute.toRealPath();
                }
                Path dir = absolute.getParent();
                return dir != null && Files.isDirectory(dir) ? dir.toRealPath().resolve(absolute.getFileName())
                        : absolute;
            } catch (IOException e) {
                throw new UncheckedIOException(path.toString(), e);
            }
        }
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

        /** DISP=(NEW,CATLG,DELETE): the dataset appears complete or not at all; owner-only, it holds account data. */
        private static void write(Path path, byte[] bytes) {
            Path dir = path.toAbsolutePath().getParent();
            Path temp = null;
            try {
                Files.createDirectories(dir);
                temp = Files.createTempFile(dir, "." + path.getFileName(), ".new",
                        PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rw-------")));
                Files.write(temp, bytes);
                Files.move(temp, path, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE);
            } catch (FileAlreadyExistsException e) {
                throw new UncheckedIOException("cannot replace " + path + " (a directory?)", e);
            } catch (IOException e) {
                throw new UncheckedIOException("cannot write " + path, e);
            } finally {
                if (temp != null) {
                    try {
                        Files.deleteIfExists(temp);
                    } catch (IOException ignored) {
                        // the rename failed and the temporary file stays: reported by the original exception
                    }
                }
            }
        }
    }
}
