package com.carddemo.batch.intcalc;

import com.carddemo.batch.framework.BatchAbendException;
import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.batch.framework.DatasetResolver;
import com.carddemo.batch.framework.GdgCatalog;
import com.carddemo.batch.framework.Generation;
import com.carddemo.batch.framework.JclJobListener;
import com.carddemo.batch.framework.JclJobs;
import com.carddemo.batch.framework.JdbcWorkDataset;
import com.carddemo.batch.framework.RecordFormat;
import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.cobol.ZonedDecimal;
import com.carddemo.common.traceability.CobolSource;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.nio.file.attribute.PosixFilePermissions;
import java.time.LocalDateTime;
import java.time.format.DateTimeParseException;
import java.util.Arrays;
import java.util.List;
import java.util.Locale;
import java.util.regex.Pattern;
import org.springframework.batch.core.BatchStatus;
import org.springframework.batch.core.job.Job;
import org.springframework.batch.core.job.JobExecution;
import org.springframework.batch.core.job.parameters.InvalidJobParametersException;
import org.springframework.batch.core.job.parameters.JobParameters;
import org.springframework.batch.core.listener.JobExecutionListener;
import org.springframework.batch.core.step.StepContribution;
import org.springframework.batch.core.step.StepExecution;
import org.springframework.batch.infrastructure.repeat.RepeatStatus;
import org.springframework.batch.core.scope.context.ChunkContext;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.jdbc.core.JdbcTemplate;

/**
 * Job {@code INTCALC} (app/jcl/INTCALC.jcl): STEP15 runs CBACT04C with {@code PARM='2022071800'}. TCATBALF, XREFFILE,
 * ACCTFILE and DISCGRP are the KSDS unloads ({@code --param=CODEPAGE=ASCII}, the line-sequential form, default; or
 * {@code EBCDIC}, RECFM=F); TRANSACT (RECFM=F, LRECL=350) is the {@code AWS.M2.CARDDEMO.SYSTRAN(+1)} generation unless
 * {@code --dd=TRANSACT=<path>} binds a file. Account rewrites go to account-service (ADR-0004, §5.2), which applies a
 * (account, PARM-DATE month) once and returns the stored amount on a replay.
 *
 * <p>Restart (architecture.md §5.2): {@value #SNAPSHOT_STEP} first unloads TCATBALF in key order to a work dataset owned
 * by the job instance. STEP15 reads that snapshot from the start on every execution (no reader state is saved),
 * replays the rewrites and rebuilds the output, so TCATBALF rows added after the snapshot (a later POSTTRAN) cannot
 * shift the row-counter TRAN-IDs of {@code 1300-B-WRITE-TX}. The snapshot is deleted once the job completes.
 *
 * <p>The run timestamp is {@code --param=RUN-TIMESTAMP=}
 * (ISO local date-time) or the one frozen for the job instance; the output is cataloged only when the step completes.
 */
@Configuration(proxyBeanMethods = false)
@CobolSource(program = "INTCALC")
@CobolSource(program = "CBACT04C")
public class IntCalcJobConfiguration {

    public static final String JOB = "INTCALC";
    public static final String STEP = "STEP15";
    public static final String SNAPSHOT_STEP = "TCATSNAP";
    public static final String CODEPAGE = "CODEPAGE";
    public static final String RUN_TIMESTAMP = "RUN-TIMESTAMP";
    static final String SYSTRAN = "AWS.M2.CARDDEMO.SYSTRAN";
    static final List<String> INPUTS = List.of("TCATBALF", "XREFFILE", "ACCTFILE", "DISCGRP");
    private static final Pattern PARM_DATE = Pattern.compile("[0-9]{4}(0[1-9]|1[0-2])[0-9 ]{0,4}");

    @Bean
    Job intCalcJob(JclJobs jcl, DatasetResolver resolver, GdgCatalog catalog, AccountInterestCycles accounts,
                   JdbcTemplate jdbc) {
        TcatbalSnapshot snapshot = new TcatbalSnapshot(resolver, jdbc);
        return jcl.job(JOB)
                .listener(snapshot)
                .validator(parameters -> {
                    jcl.requiredDds(INPUTS.toArray(String[]::new)).validate(parameters);
                    String parm = parameters.getString(BatchCommandLine.PARM);
                    if (parm == null || !PARM_DATE.matcher(parm).matches()) {
                        throw new InvalidJobParametersException(
                                "--parm must be the PARM-DATE, yyyyMM then up to 4 digits (INTCALC.jcl: 2022071800)");
                    }
                    String transact = parameters.getString(BatchCommandLine.DD_PREFIX + "TRANSACT");
                    if (transact != null && GdgCatalog.isRelativeReference(transact)
                            && !transact.equals(SYSTRAN + "(+1)")) {
                        throw new InvalidJobParametersException("TRANSACT is a new generation of " + SYSTRAN
                                + " or a file path: " + transact);
                    }
                    try {
                        codePage(parameters);
                    } catch (IllegalArgumentException e) {
                        throw new InvalidJobParametersException(CODEPAGE + " must be ASCII or EBCDIC: "
                                + parameters.getString(CODEPAGE));
                    }
                    try {
                        LocalDateTime runTime = explicitRunTime(parameters);
                        if (runTime != null && (runTime.getYear() < 0 || runTime.getYear() > 9999)) {
                            throw new InvalidJobParametersException(RUN_TIMESTAMP
                                    + " year must fit the 4-digit DB2 timestamp: " + runTime);
                        }
                    } catch (DateTimeParseException e) {
                        throw new InvalidJobParametersException(RUN_TIMESTAMP + " must be an ISO local date-time: "
                                + parameters.getString(RUN_TIMESTAMP));
                    }
                })
                .start(jcl.tasklet(SNAPSHOT_STEP, snapshot::execute).build())
                .next(jcl.tasklet(STEP, new Step15(catalog, resolver, accounts, jdbc)::execute).build())
                .build();
    }

    static CodePage codePage(JobParameters parameters) {
        return CodePage.valueOf(parameters.getString(CODEPAGE, "ASCII").toUpperCase(Locale.ROOT));
    }

    /** The job instance's TCATBALF snapshot, a {@code batch.work_dataset_record} dataset. */
    static JdbcWorkDataset snapshot(JdbcTemplate jdbc, StepExecution step) {
        return new JdbcWorkDataset(jdbc, snapshotName(step.getJobExecution().getJobInstanceId()));
    }

    static String snapshotName(long jobInstanceId) {
        return "INTCALC.TCATBALF.I" + jobInstanceId;
    }

    static RecordFormat inputFormat(JobParameters parameters) {
        return codePage(parameters) == CodePage.ASCII ? RecordFormat.LS : RecordFormat.FB;
    }

    static List<byte[]> read(DatasetResolver resolver, StepExecution step, String dd, String paragraph, int lrecl) {
        Path path = resolver.resolve(step, dd, null);
        return Step15.abendOnFailure(paragraph, () -> {
            try {
                return inputFormat(step.getJobParameters()).read(Files.readAllBytes(path), lrecl);
            } catch (IOException e) {
                throw new UncheckedIOException(e);
            }
        });
    }

    /**
     * TCATBALF (ACCESS MODE SEQUENTIAL, key TRAN-CAT-KEY) frozen for the job instance: the unload is stored in key
     * order (byte order of the 17-byte key) as the instance's work dataset. A rerun of this step replaces it. Keys and
     * balances are checked here, so a bad unload fails before any account is rewritten and a corrected one can be
     * snapshotted by the restart.
     */
    @CobolSource(program = "INTCALC")
    @CobolSource(program = "CBACT04C", paragraph = "0000-TCATBALF-OPEN")
    static final class TcatbalSnapshot implements JobExecutionListener {

        private final DatasetResolver resolver;
        private final JdbcTemplate jdbc;

        TcatbalSnapshot(DatasetResolver resolver, JdbcTemplate jdbc) {
            this.resolver = resolver;
            this.jdbc = jdbc;
        }

        @CobolSource(program = "CBACT04C", paragraph = "0000-TCATBALF-OPEN",
                note = "TCATBALF read in key order, unloaded once per job instance")
        RepeatStatus execute(StepContribution contribution, ChunkContext context) {
            StepExecution step = contribution.getStepExecution();
            List<byte[]> records = new java.util.ArrayList<>(
                    read(resolver, step, "TCATBALF", "0000-TCATBALF-OPEN", Cbact04c.TCATBAL_LENGTH));
            CodePage codePage = codePage(step.getJobParameters());
            records.forEach(r -> check(codePage, r));
            records.sort((a, b) -> Arrays.compareUnsigned(a, 0, Cbact04c.TCATBAL_KEY_LENGTH,
                    b, 0, Cbact04c.TCATBAL_KEY_LENGTH));
            JdbcWorkDataset snapshot = snapshot(jdbc, step);
            long loaded = Step15.abendOnFailure("0000-TCATBALF-OPEN", () -> {
                snapshot.truncate();
                return snapshot.load(records);
            });
            for (int i = 0; i < records.size(); i++) {
                contribution.incrementReadCount();
            }
            contribution.incrementWriteCount(loaded);
            return RepeatStatus.FINISHED;
        }

        /** Deleted only once the job is COMPLETED: a rerun of STEP15 after a crash still finds its snapshot. */
        @Override
        @CobolSource(program = "CBACT04C", paragraph = "9000-TCATBALF-CLOSE")
        public void afterJob(JobExecution job) {
            if (job.getStatus() == BatchStatus.COMPLETED) {
                new JdbcWorkDataset(jdbc, snapshotName(job.getJobInstanceId())).truncate();
            }
        }

        private static void check(CodePage codePage, byte[] r) {
            String rec = codePage.decode(r, 0, 28);
            if (!digits(rec.substring(0, 11)) || !digits(rec.substring(13, 17))) {
                throw new BatchAbendException(999, Cbact04c.PROGRAM, "1000-TCATBALF-GET-NEXT",
                        "NON-NUMERIC KEY: " + printable(rec.substring(0, 17)), null);
            }
            try {
                ZonedDecimal.decode(rec.substring(17, 28), 2, true);
            } catch (IllegalArgumentException e) {
                throw new BatchAbendException(999, Cbact04c.PROGRAM, "1000-TCATBALF-GET-NEXT",
                        "INVALID TRAN-CAT-BAL FOR KEY " + printable(rec.substring(0, 17)), e);
            }
        }

        private static String printable(String field) {
            return field.replaceAll("[^\\x20-\\x7E]", "?");
        }

        private static boolean digits(String field) {
            return field.chars().allMatch(c -> c >= '0' && c <= '9');
        }
    }

    private static LocalDateTime explicitRunTime(JobParameters parameters) {
        String value = parameters.getString(RUN_TIMESTAMP);
        return value == null ? null : LocalDateTime.parse(value);
    }

    /** STEP15 EXEC PGM=CBACT04C,PARM='2022071800'. */
    @CobolSource(program = "INTCALC")
    @CobolSource(program = "CBACT04C")
    static final class Step15 {

        private final GdgCatalog catalog;
        private final DatasetResolver resolver;
        private final AccountInterestCycles accounts;
        private final JdbcTemplate jdbc;

        Step15(GdgCatalog catalog, DatasetResolver resolver, AccountInterestCycles accounts, JdbcTemplate jdbc) {
            this.catalog = catalog;
            this.resolver = resolver;
            this.accounts = accounts;
            this.jdbc = jdbc;
        }

        @CobolSource(program = "CBACT04C", paragraph = "0000-TCATBALF-OPEN",
                note = "the five opens, the PERFORM UNTIL END-OF-FILE loop and 9000-9400 closes")
        RepeatStatus execute(StepContribution contribution, ChunkContext context) {
            StepExecution step = contribution.getStepExecution();
            JobParameters parameters = step.getJobParameters();
            CodePage codePage = codePage(parameters);
            LocalDateTime runTime = explicitRunTime(parameters);
            if (runTime == null) {
                runTime = LocalDateTime.parse(step.getJobExecution().getExecutionContext()
                        .getString(JclJobListener.RUN_TIMESTAMP));
            }
            // the instance's snapshot, never the TCATBALF DD again: rows added since cannot shift the TRAN-IDs
            JdbcWorkDataset snapshot = snapshot(jdbc, step);
            List<byte[]> tcatbal = abendOnFailure("0000-TCATBALF-OPEN", snapshot::unload);
            List<byte[]> xref = read(resolver, step, "XREFFILE", "0100-XREFFILE-OPEN", Cbact04c.XREF_LENGTH);
            List<byte[]> discgrp = read(resolver, step, "DISCGRP", "0200-DISCGRP-OPEN", Cbact04c.DISCGRP_LENGTH);
            List<byte[]> acctdata = read(resolver, step, "ACCTFILE", "0300-ACCTFILE-OPEN", Cbact04c.ACCOUNT_LENGTH);

            String transactRef = parameters.getString(BatchCommandLine.DD_PREFIX + "TRANSACT");
            Generation generation = null;
            Path transact;
            if (transactRef == null || GdgCatalog.isRelativeReference(transactRef)) {
                generation = abendOnFailure("0400-TRANFILE-OPEN", () -> catalog.allocate(SYSTRAN,
                        step.getJobExecution().getJobInstanceId(), STEP, "TRANSACT"));
                transact = generation.path();
            } else {
                transact = resolver.resolve(step, "TRANSACT", null);
            }

            Path target = transact;
            Path temp = abendOnFailure("0400-TRANFILE-OPEN", () -> open(target));
            try {
                Cbact04c cbact04c = new Cbact04c(codePage, parameters.getString(BatchCommandLine.PARM), runTime, xref,
                        acctdata, discgrp, accounts);
                Cbact04c.Result result = cbact04c.run(tcatbal);
                abendOnFailure("1300-B-WRITE-TX", () -> {
                    commit(temp, target, result.transact());
                    return null;
                });
                finish(contribution, step, generation, result);
            } finally {
                deleteQuietly(temp);
            }
            return RepeatStatus.FINISHED;
        }

        private void finish(StepContribution contribution, StepExecution step, Generation generation,
                            Cbact04c.Result result) {
            if (generation != null) {
                Generation allocated = generation;
                abendOnFailure("9400-TRANFILE-CLOSE", () -> catalog.catalog(allocated));
            }
            for (int i = 0; i < result.recordsRead(); i++) {
                contribution.incrementReadCount();
            }
            contribution.incrementWriteCount(result.transactions());
            step.getExecutionContext().putInt("ACCOUNTS-REWRITTEN", result.accountsRewritten());
        }

        /** OPEN OUTPUT TRANSACT before any account rewrite: a new owner-only file next to the DD path. */
        private static Path open(Path path) {
            try {
                Path parent = path.toAbsolutePath().getParent();
                if (Files.isDirectory(path)) {
                    throw new IllegalArgumentException("TRANSACT names a directory: " + path);
                }
                Files.createDirectories(parent);
                return Files.createTempFile(parent, ".TRANSACT", ".tmp",
                        PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rw-------")));
            } catch (IOException e) {
                throw new UncheckedIOException(e);
            }
        }

        /** DISP=(NEW,CATLG,DELETE): the records are written to the open file, then renamed over the DD path. */
        private static void commit(Path temp, Path path, byte[] data) {
            try {
                Files.write(temp, data);
                Files.move(temp, path, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE);
            } catch (IOException e) {
                throw new UncheckedIOException(e);
            }
        }

        private static void deleteQuietly(Path temp) {
            try {
                Files.deleteIfExists(temp);
            } catch (IOException e) {
                // left as an orphan .tmp file
            }
        }

        /** A failed file operation PERFORMs 9999-ABEND-PROGRAM: MOVE 999 TO ABCODE, CALL 'CEE3ABD'. */
        @CobolSource(program = "CBACT04C", paragraph = "9999-ABEND-PROGRAM")
        static <T> T abendOnFailure(String paragraph, java.util.function.Supplier<T> operation) {
            try {
                return operation.get();
            } catch (BatchAbendException e) {
                throw e;
            } catch (RuntimeException e) {
                throw new BatchAbendException(999, Cbact04c.PROGRAM, paragraph, e.getMessage(), e);
            }
        }
    }
}
