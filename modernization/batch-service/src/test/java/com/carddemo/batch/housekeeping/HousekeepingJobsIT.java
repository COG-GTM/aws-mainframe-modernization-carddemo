package com.carddemo.batch.housekeeping;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.batch.BatchServiceApplication;
import com.carddemo.batch.batchwindow.BatchWindow;
import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.batch.framework.BatchJobRunner;
import com.carddemo.batch.framework.BatchRunResult;
import com.carddemo.common.testsupport.CarddemoPostgres;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.UUID;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.DefaultApplicationArguments;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;

/** TRANBKP then COMBTRAN on DD files, and CLOSEFIL/OPENFIL on {@code batch.batch_window} (PostgreSQL 16). */
@SpringBootTest(classes = BatchServiceApplication.class, webEnvironment = SpringBootTest.WebEnvironment.NONE)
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

    @Autowired
    BatchJobRunner runner;

    @Autowired
    BatchWindow window;

    static String tran(String id, String rest) {
        return (id + " ".repeat(16)).substring(0, 16) + (rest + " ".repeat(334)).substring(0, 334);
    }

    BatchRunResult run(String job, String... args) {
        String[] all = new String[args.length + 2];
        all[0] = "--job=" + job;
        System.arraycopy(args, 0, all, 1, args.length);
        all[args.length + 1] = "--param=RUN=" + UUID.randomUUID();
        return runner.run(BatchCommandLine.parse(new DefaultApplicationArguments(all)));
    }

    @Test
    void tranbkpBacksUpAndEmptiesTransactThenCombtranMergesInKeyOrder() throws IOException {
        Path transact = DATASETS.resolve("transact.txt");
        Files.writeString(transact, tran("0000000000000003", "C") + "\n" + tran("0000000000000001", "A") + "\n",
                StandardCharsets.ISO_8859_1);

        BatchRunResult backup = run("TRANBKP", "--dd=FILEIN=" + transact);

        assertThat(backup.returnCode()).isZero();
        assertThat(Files.size(transact)).isZero();

        Path systran = DATASETS.resolve("systran");
        Files.writeString(systran, tran("0000000000000002", "B") + tran("0000000000000001", "DUP"),
                StandardCharsets.ISO_8859_1);
        Path combined = DATASETS.resolve("combined");
        BatchRunResult combine = run("COMBTRAN", "--dd=SORTIN2=" + systran, "--dd=SORTOUT=" + combined,
                "--dd=TRANSACT=" + combined, "--dd=TRANVSAM=" + transact);

        String merged = Files.readString(combined, StandardCharsets.ISO_8859_1);
        assertThat(merged).hasSize(4 * 350);
        assertThat(merged.substring(0, 17)).isEqualTo("0000000000000001A");
        assertThat(merged.substring(350, 367)).isEqualTo("0000000000000001D");
        assertThat(merged.substring(700, 717)).isEqualTo("0000000000000002B");
        assertThat(merged.substring(1050, 1067)).isEqualTo("0000000000000003C");
        assertThat(combine.returnCode()).as("duplicate key 1 is not loaded").isEqualTo(8);
        assertThat(Files.readAllLines(transact, StandardCharsets.ISO_8859_1)).hasSize(3);
    }

    @Test
    void closefilClosesTheCicsFilesUntilOpenfil() {
        assertThat(run("CLOSEFIL").returnCode()).isZero();
        assertThat(window.closedFiles()).containsExactlyInAnyOrderElementsOf(BatchWindow.FILES);
        assertThat(run("OPENFIL").returnCode()).isZero();
        assertThat(window.closedFiles()).isEmpty();
    }
}
