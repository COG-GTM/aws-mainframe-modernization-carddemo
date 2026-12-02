package com.carddemo.batch.housekeeping;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.batch.BatchServiceApplication;
import com.carddemo.batch.batchwindow.BatchWindow;
import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.batch.framework.BatchJobRunner;
import com.carddemo.batch.framework.BatchRunResult;
import com.carddemo.batch.utility.SystemOfRecord;
import com.carddemo.batch.framework.GdgCatalog;
import com.carddemo.batch.framework.Generation;
import com.carddemo.batch.tranbkp.TranBkpJobConfiguration;
import com.carddemo.common.testsupport.CarddemoPaths;
import com.carddemo.common.testsupport.CarddemoPostgres;
import com.carddemo.dataloader.Dataset;
import com.carddemo.dataloader.Datasets;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.TreeMap;
import java.util.UUID;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.DefaultApplicationArguments;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.boot.test.context.TestConfiguration;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Import;
import org.springframework.context.annotation.Primary;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;

/**
 * TRANBKP then COMBTRAN against the transaction KSDS of record, and CLOSEFIL/OPENFIL on {@code batch.batch_window}
 * (PostgreSQL 16). transaction-service's bulk-load API is stood in for by {@link Transactions} (its own ITs cover it).
 */
@SpringBootTest(classes = BatchServiceApplication.class, webEnvironment = SpringBootTest.WebEnvironment.NONE)
@Import(HousekeepingJobsIT.StandIn.class)
class HousekeepingJobsIT {

    private static final Path DATASETS;

    static {
        try {
            DATASETS = Files.createTempDirectory("carddemo-housekeeping");
        } catch (IOException e) {
            throw new ExceptionInInitializerError(e);
        }
    }

    @DynamicPropertySource
    static void properties(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "batch");
        registry.add("carddemo.batch.datasets-root", DATASETS::toString);
    }

    /** transaction.transactions as transaction-service's bulk load keeps it: rows by key, existing keys kept. */
    static final class Transactions implements SystemOfRecord {
        final TreeMap<String, byte[]> rows = new TreeMap<>();

        @Override
        public Result load(Dataset.Table table, List<byte[]> records) {
            List<String> duplicates = new ArrayList<>();
            int inserted = 0;
            for (byte[] record : records) {
                String key = new String(record, 0, 16, StandardCharsets.ISO_8859_1);
                if (rows.putIfAbsent(key, record) == null) {
                    inserted++;
                } else {
                    duplicates.add(key);
                }
            }
            return new Result(inserted, duplicates);
        }

        boolean failDeletes;

        @Override
        public List<byte[]> unload(Dataset.Table table) {
            return new ArrayList<>(rows.values());
        }

        @Override
        public int delete(Dataset.Table table, List<byte[]> records) {
            if (failDeletes) {
                throw new IllegalStateException("transaction-service unavailable");
            }
            int deleted = 0;
            for (byte[] record : records) {
                deleted += rows.remove(new String(record, 0, 16, StandardCharsets.ISO_8859_1)) == null ? 0 : 1;
            }
            return deleted;
        }

        @Override
        public int truncate(Dataset.Table table) {
            throw new UnsupportedOperationException();
        }
    }

    @TestConfiguration
    static class StandIn {
        @Bean
        @Primary
        Transactions transactions() {
            return new Transactions();
        }
    }

    @Autowired
    BatchJobRunner runner;

    @Autowired
    BatchWindow window;

    @Autowired
    Transactions tables;

    @Autowired
    GdgCatalog catalog;

    @Autowired
    org.springframework.jdbc.core.JdbcTemplate jdbc;

    /** A DALYTRAN sample line (the same 350-byte layout as TRAN-RECORD) under transaction id {@code id}. */
    static byte[] tran(int sample, String id) throws IOException {
        List<String> lines = Files.readAllLines(CarddemoPaths.find("app/data/ASCII/dailytran.txt"),
                StandardCharsets.ISO_8859_1);
        String line = (lines.get(sample) + " ".repeat(350)).substring(0, 350);
        return (id + line.substring(16)).getBytes(StandardCharsets.ISO_8859_1);
    }

    private static byte[] concat(byte[]... records) {
        java.io.ByteArrayOutputStream out = new java.io.ByteArrayOutputStream();
        for (byte[] record : records) {
            out.writeBytes(record);
        }
        return out.toByteArray();
    }

    BatchRunResult run(String job, String... args) {
        return runInstance(job, UUID.randomUUID().toString(), args);
    }

    /** Runs (or restarts, if it failed) the instance of {@code job} identified by {@code run}. */
    BatchRunResult runInstance(String job, String run, String... args) {
        String[] all = new String[args.length + 2];
        all[0] = "--job=" + job;
        System.arraycopy(args, 0, all, 1, args.length);
        all[args.length + 1] = "--param=RUN=" + run;
        return runner.run(BatchCommandLine.parse(new DefaultApplicationArguments(all)));
    }

    @Test
    void tranbkpBacksUpAndEmptiesTransactThenCombtranLoadsItInKeyOrder() throws IOException {
        byte[] one = tran(0, "0000000000000001");
        byte[] two = tran(1, "0000000000000002");
        byte[] three = tran(2, "0000000000000003");
        tables.rows.clear();
        assertThat(tables.load(Datasets.TRANSACTIONS, List.of(three, one)).inserted()).isEqualTo(2);

        BatchRunResult backup = run("TRANBKP");

        assertThat(backup.returnCode()).isZero();
        assertThat(tables.rows).isEmpty();

        Path systran = DATASETS.resolve("systran");
        byte[] duplicate = tran(3, "0000000000000001");
        Files.write(systran, concat(two, duplicate));
        Path combined = DATASETS.resolve("combined");
        // SORTIN is TRANSACT.BKUP(0), the generation TRANBKP just cataloged; TRANSACT defaults to SORTOUT
        BatchRunResult combine = run("COMBTRAN", "--dd=SORTIN2=" + systran, "--dd=SORTOUT=" + combined);

        assertThat(Files.readAllBytes(combined)).isEqualTo(concat(one, duplicate, two, three));
        assertThat(combine.returnCode()).as("duplicate key 1 is not loaded").isEqualTo(8);
        assertThat(tables.rows.values()).containsExactly(one, two, three);
    }

    @Test
    void tranbkpRestartedAfterAFailedDeleteOnlyDeletesTheBackedUpRows() throws IOException {
        byte[] one = tran(0, "0000000000000011");
        byte[] three = tran(2, "0000000000000013");
        tables.rows.clear();
        tables.load(Datasets.TRANSACTIONS, List.of(three, one));
        String base = TranBkpJobConfiguration.BACKUP.substring(0, TranBkpJobConfiguration.BACKUP.length() - 4);
        int generationsBefore = catalog.generations(base).size();
        String run = UUID.randomUUID().toString();

        tables.failDeletes = true;
        BatchRunResult failed;
        try {
            failed = runInstance("TRANBKP", run);
        } finally {
            tables.failDeletes = false;
        }

        assertThat(failed.returnCode()).as("STEP05 failed after STEP05R cataloged the backup").isNotZero();
        Generation backup = catalog.resolve(base, 0).orElseThrow();
        assertThat(backup.status()).isEqualTo(Generation.Status.CATALOGED);
        byte[] backedUp = Files.readAllBytes(backup.path());
        assertThat(backedUp).isEqualTo(concat(one, three));
        assertThat(tables.rows).hasSize(2);

        byte[] postedAfterUnload = tran(1, "0000000000000012");
        tables.load(Datasets.TRANSACTIONS, List.of(postedAfterUnload));

        BatchRunResult restarted = runInstance("TRANBKP", run, "--dd=FILEOUT=" + DATASETS.resolve("rebound"));

        assertThat(restarted.returnCode()).isZero();
        assertThat(restarted.execution().getJobInstanceId()).isEqualTo(failed.execution().getJobInstanceId());
        assertThat(catalog.generations(base)).hasSize(generationsBefore + 1);
        assertThat(catalog.resolve(base, 0).orElseThrow().id()).isEqualTo(backup.id());
        assertThat(Files.readAllBytes(backup.path())).isEqualTo(backedUp);
        assertThat(tables.rows.values()).containsExactly(postedAfterUnload);
    }

    @Test
    void tranbkpRestartRefusesABackupReplacedSinceStep05r() throws IOException {
        byte[] one = tran(0, "0000000000000021");
        byte[] two = tran(1, "0000000000000022");
        tables.rows.clear();
        tables.load(Datasets.TRANSACTIONS, List.of(one, two));
        String base = TranBkpJobConfiguration.BACKUP.substring(0, TranBkpJobConfiguration.BACKUP.length() - 4);
        String run = UUID.randomUUID().toString();
        tables.failDeletes = true;
        try {
            assertThat(runInstance("TRANBKP", run).returnCode()).isNotZero();
        } finally {
            tables.failDeletes = false;
        }
        Path backup = catalog.resolve(base, 0).orElseThrow().path();
        Files.write(backup, two);

        assertThat(runInstance("TRANBKP", run).returnCode()).as("STEP05 refuses the replaced file").isNotZero();
        assertThat(tables.rows.values()).containsExactly(one, two);
    }

    @Test
    void closefilClosesTheCicsFilesUntilOpenfil() {
        assertThat(run("CLOSEFIL").returnCode()).isZero();
        assertThat(window.closedFiles()).containsExactlyInAnyOrderElementsOf(BatchWindow.FILES);
        assertThat(run("OPENFIL").returnCode()).isZero();
        assertThat(window.closedFiles()).isEmpty();
    }

    @Test
    void anAbandonedInstanceNoLongerHoldsItsFilesClosed() {
        BatchRunResult close = run("CLOSEFIL");
        assertThat(window.closedFiles()).isNotEmpty();
        jdbc.update("update batch.batch_job_execution set status = 'ABANDONED' where job_execution_id = ?",
                close.execution().getId());
        assertThat(window.closedFiles()).isEmpty();
        assertThat(run("OPENFIL").returnCode()).isZero();
    }

    @Test
    void waitstepWaitsTheSysinHundredths() throws IOException {
        Path sysin = DATASETS.resolve("waitstep.sysin");
        Files.writeString(sysin, "00000050\n");
        BatchRunResult wait = run("WAITSTEP", "--sysin=" + sysin);
        assertThat(wait.returnCode()).isZero();
        var step = wait.execution().getStepExecutions().stream().filter(e -> e.getStepName().equals("WAIT"))
                .findFirst().orElseThrow();
        assertThat(java.time.Duration.between(step.getStartTime(), step.getEndTime())).as("step WAIT itself")
                .isGreaterThanOrEqualTo(java.time.Duration.ofMillis(500));
    }
}
