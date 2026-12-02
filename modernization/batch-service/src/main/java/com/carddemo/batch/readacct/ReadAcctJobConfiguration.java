package com.carddemo.batch.readacct;

import com.carddemo.batch.framework.BatchAbendException;
import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.batch.framework.DatasetResolver;
import com.carddemo.batch.framework.GdgCatalog;
import com.carddemo.batch.framework.JclJobs;
import com.carddemo.batch.framework.RecordFormat;
import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.traceability.CobolSource;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.ByteBuffer;
import java.nio.channels.SeekableByteChannel;
import java.nio.file.FileAlreadyExistsException;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.nio.file.StandardOpenOption;
import java.nio.file.attribute.PosixFilePermissions;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.UUID;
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
 * Job {@code READACCT} (app/jcl/READACCT.jcl): PREDEL deletes the three outputs, STEP05 runs CBACT01C, which reads
 * ACCTFILE in key order and writes OUTFILE (FB 107), ARRYFILE (FB 110) and VBRCFILE (VB, LRECL 84). ACCTFILE is the
 * account KSDS as its unload: {@code --param=CODEPAGE=ASCII} (default, the line-sequential form GnuCOBOL and the s3.4
 * unloader write) or {@code EBCDIC} (RECFM=F, 300). Outputs are written in the same code page, owner-only, each through
 * a new file renamed over the DD path (a symlink there is replaced, not followed). PREDEL is folded into STEP05, so a
 * restart repeats it: the DD bindings are checked first (no output may name the file of another DD, DISP=NEW), then the
 * previous outputs are deleted, and if the step fails the outputs it wrote are deleted again (DISP=(NEW,CATLG,DELETE)).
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
                .validator(parameters -> {
                    jcl.requiredDds("ACCTFILE").validate(parameters);
                    for (String dd : OUTPUTS) {
                        String reference = parameters.getString(BatchCommandLine.DD_PREFIX + dd);
                        if (reference == null) {
                            throw new InvalidJobParametersException("output DD " + dd + " is not bound");
                        }
                        if (GdgCatalog.isRelativeReference(reference)) {
                            throw new InvalidJobParametersException("output DD " + dd
                                    + " is a cataloged dataset, not a GDG generation: " + reference);
                        }
                    }
                    try {
                        codePage(parameters);
                    } catch (IllegalArgumentException e) {
                        throw new InvalidJobParametersException(CODEPAGE + " must be ASCII or EBCDIC: "
                                + parameters.getString(CODEPAGE));
                    }
                })
                .start(jcl.tasklet("STEP05", new Step05(resolver)::execute).build())
                .build();
    }

    static CodePage codePage(JobParameters parameters) {
        return CodePage.valueOf(parameters.getString(CODEPAGE, "ASCII").toUpperCase(Locale.ROOT));
    }

    /** STEP05 EXEC PGM=CBACT01C, preceded by PREDEL EXEC PGM=IEFBR14 (DD01-DD03 DISP=(MOD,DELETE,DELETE)). */
    @CobolSource(program = "READACCT")
    @CobolSource(program = "CBACT01C")
    static final class Step05 {

        private final DatasetResolver resolver;

        Step05(DatasetResolver resolver) {
            this.resolver = resolver;
        }

        @CobolSource(program = "CBACT01C", paragraph = "0000-ACCTFILE-OPEN",
                note = "PREDEL, then 2000/3000/4000 opens, the PERFORM UNTIL END-OF-FILE loop and 9000-ACCTFILE-CLOSE")
        RepeatStatus execute(StepContribution contribution, ChunkContext context) {
            StepExecution step = contribution.getStepExecution();
            CodePage codePage = codePage(step.getJobParameters());
            RecordFormat input = codePage == CodePage.ASCII ? RecordFormat.LS : RecordFormat.FB;
            Path acctfile = resolver.resolve(step, "ACCTFILE", null);
            Map<String, Path> outputs = new LinkedHashMap<>();
            for (String dd : OUTPUTS) {
                outputs.put(dd, resolver.resolve(step, dd, null));
            }
            // output directories exist before identities are taken, so no part of an output path is still unresolved
            outputs.values().forEach(Step05::createParent);
            checkDistinct(acctfile, outputs);
            outputs.values().forEach(Step05::delete);
            byte[] acctdata = abendOnFailure("0000-ACCTFILE-OPEN", () -> read(acctfile));
            List<byte[]> accounts = abendOnFailure("1000-ACCTFILE-GET-NEXT",
                    () -> input.read(acctdata, ReadAcctRecords.ACCOUNT_LENGTH));
            ReadAcctRecords cbact01c = new ReadAcctRecords(codePage);
            Map<String, ByteArrayOutputStream> data = new LinkedHashMap<>();
            OUTPUTS.forEach(dd -> data.put(dd, new ByteArrayOutputStream()));
            long number = 0;
            for (byte[] account : accounts) {
                ReadAcctRecords.Output written = cbact01c.process(account, ++number);
                data.get("OUTFILE").writeBytes(written.out());
                data.get("ARRYFILE").writeBytes(written.array());
                data.get("VBRCFILE").writeBytes(ReadAcctRecords.variable(written.vb1()));
                data.get("VBRCFILE").writeBytes(ReadAcctRecords.variable(written.vb2()));
                contribution.incrementReadCount();
                contribution.incrementWriteCount(4);
            }
            try {
                outputs.forEach((dd, path) -> abendOnFailure(WRITE_PARAGRAPHS.get(dd), () -> {
                    write(path, data.get(dd).toByteArray());
                    return null;
                }));
            } catch (RuntimeException e) {
                outputs.values().forEach(Step05::deleteQuietly);
                throw e;
            }
            return RepeatStatus.FINISHED;
        }

        private static final Map<String, String> WRITE_PARAGRAPHS = Map.of("OUTFILE", "1350-WRITE-ACCT-RECORD",
                "ARRYFILE", "1450-WRITE-ARRY-RECORD", "VBRCFILE", "1550-WRITE-VB1-RECORD");

        /** A failed file operation PERFORMs 9999-ABEND-PROGRAM: MOVE 999 TO ABCODE, CALL 'CEE3ABD'. */
        @CobolSource(program = "CBACT01C", paragraph = "9999-ABEND-PROGRAM")
        private static <T> T abendOnFailure(String paragraph, java.util.function.Supplier<T> operation) {
            try {
                return operation.get();
            } catch (BatchAbendException e) {
                throw e;
            } catch (RuntimeException e) {
                throw new BatchAbendException(999, "CBACT01C", paragraph, e.getMessage(), e);
            }
        }

        /**
         * DISP=NEW: an output may not name the file of ACCTFILE or of another output, nor a directory holding one
         * (symlinks and .. resolved), so deleting it cannot remove another bound dataset.
         */
        private static void checkDistinct(Path acctfile, Map<String, Path> outputs) {
            Map<Path, String> seen = new LinkedHashMap<>();
            seen.put(identity(acctfile), "ACCTFILE");
            outputs.forEach((dd, path) -> {
                Path id = identity(path);
                seen.forEach((other, otherDd) -> {
                    if (other.startsWith(id) || id.startsWith(other)) {
                        throw new IllegalStateException("DD " + dd + " names the same dataset as DD " + otherDd
                                + " or a directory holding it: " + path);
                    }
                });
                seen.put(id, dd);
            });
        }

        /**
         * The file a path names: the real path (resolved by the OS) of its nearest existing ancestor, plus the
         * components that do not exist yet (none of them can be a link).
         */
        private static Path identity(Path path) {
            Path existing = path.toAbsolutePath();
            java.util.Deque<Path> missing = new java.util.ArrayDeque<>();
            try {
                while (existing.getParent() != null && !Files.exists(existing)) {
                    missing.push(existing.getFileName());
                    existing = existing.getParent();
                }
                Path identity = existing.toRealPath();
                for (Path name : missing) {
                    identity = identity.resolve(name);
                }
                return identity.normalize();
            } catch (IOException e) {
                throw new UncheckedIOException(path.toString(), e);
            }
        }

        private static byte[] read(Path path) {
            try {
                return Files.readAllBytes(path);
            } catch (IOException e) {
                throw new UncheckedIOException("ACCTFILE " + path, e);
            }
        }

        private static void delete(Path path) {
            try {
                Files.deleteIfExists(path);
            } catch (IOException e) {
                throw new UncheckedIOException("cannot delete " + path, e);
            }
        }

        private static void deleteQuietly(Path path) {
            try {
                Files.deleteIfExists(path);
            } catch (IOException ignored) {
                // the write failure is reported; a leftover output is named by the rerun's delete
            }
        }

        private static void createParent(Path path) {
            try {
                Files.createDirectories(path.toAbsolutePath().getParent());
            } catch (IOException e) {
                throw new UncheckedIOException("cannot create the directory of " + path, e);
            }
        }

        /** The dataset appears complete or not at all; owner-only, it holds account data. */
        private static void write(Path path, byte[] bytes) {
            Path dir = path.toAbsolutePath().getParent();
            Path temp = null;
            try {
                Files.createDirectories(dir);
                // one exclusive, no-follow open: the temporary entry cannot be swapped between create and write
                temp = dir.resolve("." + UUID.randomUUID() + ".new");
                try (SeekableByteChannel channel = Files.newByteChannel(temp, Set.of(StandardOpenOption.CREATE_NEW,
                        StandardOpenOption.WRITE, LinkOption.NOFOLLOW_LINKS),
                        PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rw-------")))) {
                    ByteBuffer buffer = ByteBuffer.wrap(bytes);
                    while (buffer.hasRemaining()) {
                        channel.write(buffer);
                    }
                }
                Files.move(temp, path, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE);
            } catch (FileAlreadyExistsException e) {
                throw new UncheckedIOException("cannot replace " + path + " (a directory?)", e);
            } catch (IOException e) {
                throw new UncheckedIOException("cannot write " + path, e);
            } finally {
                if (temp != null) {
                    deleteQuietly(temp);
                }
            }
        }
    }
}
