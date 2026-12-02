package com.carddemo.batch.housekeeping;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.batch.BatchServiceApplication;
import com.carddemo.batch.batchwindow.BatchWindow;
import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.batch.framework.BatchJobRunner;
import com.carddemo.batch.framework.BatchRunResult;
import com.carddemo.batch.utility.SystemOfRecord;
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

        @Override
        public List<byte[]> unloadAndReset(Dataset.Table table) {
            List<byte[]> records = new ArrayList<>(rows.values());
            rows.clear();
            return records;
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
        String[] all = new String[args.length + 2];
        all[0] = "--job=" + job;
        System.arraycopy(args, 0, all, 1, args.length);
        all[args.length + 1] = "--param=RUN=" + UUID.randomUUID();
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
    void closefilClosesTheCicsFilesUntilOpenfil() {
        assertThat(run("CLOSEFIL").returnCode()).isZero();
        assertThat(window.closedFiles()).containsExactlyInAnyOrderElementsOf(BatchWindow.FILES);
        assertThat(run("OPENFIL").returnCode()).isZero();
        assertThat(window.closedFiles()).isEmpty();
    }
}
