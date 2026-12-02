package com.carddemo.batch.intcalc;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.batch.BatchServiceApplication;
import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.batch.framework.BatchJobRunner;
import com.carddemo.batch.framework.BatchRunResult;
import com.carddemo.batch.framework.GdgCatalog;
import com.carddemo.batch.framework.Generation;
import com.carddemo.batch.framework.JclJobListener;
import com.carddemo.common.cobol.ZonedDecimal;
import com.carddemo.common.testsupport.CarddemoPostgres;
import java.io.IOException;
import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
import java.util.UUID;
import org.junit.jupiter.api.Test;
import org.springframework.batch.core.BatchStatus;
import org.springframework.batch.core.job.JobExecution;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.DefaultApplicationArguments;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.boot.test.context.TestConfiguration;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Primary;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;

/**
 * s4.8 INTCALC restart (architecture.md §5.2): an execution that fails mid-STEP15, followed by TCATBALF rows a later
 * POSTTRAN adds, restarts to the same SYSTRAN generation and account balances as an uninterrupted run.
 */
@SpringBootTest(classes = {BatchServiceApplication.class, IntCalcRestartIT.Accounts.class},
        webEnvironment = SpringBootTest.WebEnvironment.NONE)
class IntCalcRestartIT {

    private static final Path DATASETS;
    private static final String PARM = "2022071800";

    static {
        try {
            DATASETS = Files.createTempDirectory("carddemo-intcalc");
        } catch (IOException e) {
            throw new ExceptionInInitializerError(e);
        }
    }

    @DynamicPropertySource
    static void properties(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "batch");
        registry.add("carddemo.batch.datasets-root", DATASETS::toString);
    }

    /** account-service's interest-cycle ledger: one apply per (account, month), a replay returns the stored amount. */
    @TestConfiguration(proxyBeanMethods = false)
    static class Accounts {
        @Bean
        @Primary
        Ledger ledger() {
            return new Ledger();
        }
    }

    static final class Ledger implements AccountInterestCycles {
        final Map<Long, BigDecimal> balances = new TreeMap<>();
        final Map<String, BigDecimal> cycles = new TreeMap<>();
        int calls;
        int failOnCall;

        void reset() {
            balances.clear();
            cycles.clear();
            calls = 0;
            failOnCall = 0;
            for (long acct = 1; acct <= 4; acct++) {
                balances.put(acct, new BigDecimal("1000.00").multiply(BigDecimal.valueOf(acct)));
            }
        }

        @Override
        public BigDecimal apply(long acctId, String parmDate, BigDecimal totalInterest) {
            if (++calls == failOnCall) {
                throw new IllegalStateException("account-service unavailable");
            }
            String key = acctId + "/" + parmDate.substring(0, 6);
            BigDecimal stored = cycles.get(key);
            if (stored != null) {
                return stored;
            }
            cycles.put(key, totalInterest);
            balances.merge(acctId, totalInterest, BigDecimal::add);
            return totalInterest;
        }

        /** ACCT-CURR-BAL S9(10)V99 of every account, in key order, as the record bytes hold it. */
        byte[] balanceBytes() {
            StringBuilder out = new StringBuilder();
            balances.forEach((acct, bal) -> out.append(String.format("%011d", acct))
                    .append(ZonedDecimal.encode(bal, 12, 2, true)));
            return out.toString().getBytes(StandardCharsets.US_ASCII);
        }
    }

    @Autowired
    BatchJobRunner runner;

    @Autowired
    GdgCatalog catalog;

    @Autowired
    Ledger ledger;

    @Autowired
    JdbcTemplate jdbc;

    @Test
    void restartAfterMidStepFailureAndNewTcatbalRowsMatchesAnUninterruptedRun() throws IOException {
        Path dir = Files.createTempDirectory(DATASETS, "in");
        List<String> tcatbal = new ArrayList<>(List.of(tcatbal(1, "01", 1, "1234.56"), tcatbal(1, "01", 2, "500.00"),
                tcatbal(2, "01", 1, "1200.00"), tcatbal(3, "01", 1, "-100.00"), tcatbal(3, "01", 2, "80.00"),
                tcatbal(4, "01", 1, "750.00")));
        Path tcatbalFile = write(dir, "tcatbal.txt", tcatbal);
        List<String> dds = List.of("--dd=TCATBALF=" + tcatbalFile,
                "--dd=XREFFILE=" + write(dir, "cardxref.txt", List.of(xref(1), xref(2), xref(3), xref(4))),
                "--dd=ACCTFILE=" + write(dir, "acctdata.txt", List.of(account(1), account(2), account(3),
                        account(4))),
                "--dd=DISCGRP=" + write(dir, "discgrp.txt", List.of(disc("01", 1, "15.00"),
                        disc("01", 2, "25.00"))));
        String instance = "--param=RUN=" + UUID.randomUUID();

        // execution 1: account 1 is rewritten, then the account-service call for account 2 fails
        ledger.reset();
        ledger.failOnCall = 2;
        BatchRunResult failed = launch(dds, instance);
        assertThat(failed.execution().getStatus()).isEqualTo(BatchStatus.FAILED);
        assertThat(failed.returnCode()).isEqualTo(16);
        long instanceId = failed.execution().getJobInstanceId();
        assertThat(ledger.cycles).containsOnlyKeys("1/202207");
        assertThat(catalog.ownGeneration(IntCalcJobConfiguration.SYSTRAN, instanceId).map(Generation::status))
                .as("nothing cataloged before STEP15 completes")
                .isNotEqualTo(java.util.Optional.of(Generation.Status.CATALOGED));
        assertThat(snapshotRows(instanceId)).isEqualTo(tcatbal.size());

        // a later POSTTRAN adds category balances, one of them ahead of every existing key of account 2
        tcatbal.add(1, tcatbal(1, "01", 3, "9000.00"));
        tcatbal.add(tcatbal(2, "01", 2, "640.00"));
        Files.write(tcatbalFile, String.join("\n", tcatbal).concat("\n").getBytes(StandardCharsets.US_ASCII));

        BatchRunResult restarted = launch(dds, instance);
        JobExecution restart = restarted.execution();
        assertThat(restarted.returnCode()).isZero();
        assertThat(restart.getJobInstanceId()).isEqualTo(instanceId);
        assertThat(restart.getStepExecutions()).extracting(s -> s.getStepName())
                .as("the snapshot is not taken again").containsExactly(IntCalcJobConfiguration.STEP);
        assertThat(restart.getExecutionContext().getString(JclJobListener.RUN_TIMESTAMP))
                .isEqualTo(failed.execution().getExecutionContext().getString(JclJobListener.RUN_TIMESTAMP));
        byte[] restartedSystran = Files.readAllBytes(cataloged(instanceId).path());
        byte[] restartedBalances = ledger.balanceBytes();
        assertThat(snapshotRows(instanceId)).as("snapshot deleted with STEP15").isZero();

        // uninterrupted run on the original TCATBALF, same PARM and run timestamp, fresh account state
        tcatbal.remove(tcatbal.size() - 1);
        tcatbal.remove(1);
        Files.write(tcatbalFile, String.join("\n", tcatbal).concat("\n").getBytes(StandardCharsets.US_ASCII));
        ledger.reset();
        String runTimestamp = restart.getExecutionContext().getString(JclJobListener.RUN_TIMESTAMP);
        BatchRunResult uninterrupted = launch(dds, "--param=RUN=" + UUID.randomUUID(),
                "--param=RUN-TIMESTAMP=" + runTimestamp);
        assertThat(uninterrupted.returnCode()).isZero();
        byte[] expectedSystran = Files.readAllBytes(cataloged(uninterrupted.execution().getJobInstanceId()).path());

        assertThat(expectedSystran).hasSize(6 * Cbact04c.TRAN_LENGTH);
        assertThat(restartedSystran).isEqualTo(expectedSystran);
        assertThat(restartedBalances).isEqualTo(ledger.balanceBytes());
        assertThat(new String(restartedSystran, 0, 16, StandardCharsets.US_ASCII)).isEqualTo(PARM + "000001");
    }

    @Test
    void aMalformedUnloadFailsTheSnapshotBeforeAnyRewriteAndACorrectedOneRestarts() throws IOException {
        Path dir = Files.createTempDirectory(DATASETS, "bad");
        String bad = tcatbal(2, "01", 1, "1200.00").replaceFirst("^0", "X");
        Path tcatbalFile = write(dir, "tcatbal.txt", List.of(tcatbal(1, "01", 1, "1234.56"), bad));
        List<String> dds = List.of("--dd=TCATBALF=" + tcatbalFile,
                "--dd=XREFFILE=" + write(dir, "cardxref.txt", List.of(xref(1), xref(2))),
                "--dd=ACCTFILE=" + write(dir, "acctdata.txt", List.of(account(1), account(2))),
                "--dd=DISCGRP=" + write(dir, "discgrp.txt", List.of(disc("01", 1, "15.00"))));
        String instance = "--param=RUN=" + UUID.randomUUID();
        ledger.reset();

        BatchRunResult failed = launch(dds, instance, "--param=RUN-TIMESTAMP=2022-07-18T00:00");
        assertThat(failed.returnCode()).isEqualTo(16);
        assertThat(failed.execution().getStepExecutions()).extracting(s -> s.getStepName())
                .containsExactly(IntCalcJobConfiguration.SNAPSHOT_STEP);
        assertThat(ledger.cycles).isEmpty();

        write(dir, "tcatbal.txt", List.of(tcatbal(1, "01", 1, "1234.56"), tcatbal(2, "01", 1, "1200.00")));
        BatchRunResult restarted = launch(dds, instance, "--param=RUN-TIMESTAMP=2022-07-18T00:00");
        assertThat(restarted.returnCode()).isZero();
        assertThat(ledger.cycles).containsOnlyKeys("1/202207");
        assertThat(Files.readAllBytes(cataloged(restarted.execution().getJobInstanceId()).path()))
                .hasSize(2 * Cbact04c.TRAN_LENGTH);
    }

    private BatchRunResult launch(List<String> dds, String... params) {
        List<String> args = new ArrayList<>(List.of("--job=INTCALC", "--parm=" + PARM));
        args.addAll(dds);
        args.addAll(List.of(params));
        return runner.run(BatchCommandLine.parse(new DefaultApplicationArguments(args.toArray(String[]::new))));
    }

    private Generation cataloged(long instanceId) {
        Generation g = catalog.ownGeneration(IntCalcJobConfiguration.SYSTRAN, instanceId).orElseThrow();
        assertThat(g.status()).isEqualTo(Generation.Status.CATALOGED);
        return g;
    }

    private int snapshotRows(long instanceId) {
        return jdbc.queryForObject("select count(*) from batch.work_dataset_record where dataset = ?", Integer.class,
                "INTCALC.TCATBALF.I" + instanceId);
    }

    private static Path write(Path dir, String name, List<String> lines) throws IOException {
        return Files.write(dir.resolve(name), String.join("\n", lines).concat("\n").getBytes(StandardCharsets.US_ASCII));
    }

    private static String tcatbal(long acct, String type, int cat, String balance) {
        return String.format("%011d%s%04d%s%22s", acct, type, cat,
                ZonedDecimal.encode(new BigDecimal(balance), 11, 2, true), "");
    }

    private static String xref(long acct) {
        return String.format("%-16s%09d%011d%14s", "41110000000000" + String.format("%02d", acct), acct, acct, "");
    }

    private static String account(long acct) {
        return String.format("%-300s", String.format("%011d", acct) + " ".repeat(101) + String.format("%-10s", ""));
    }

    private static String disc(String type, int cat, String rate) {
        return String.format("%-10s%s%04d%s%28s", "DEFAULT", type, cat,
                ZonedDecimal.encode(new BigDecimal(rate), 6, 2, true), "");
    }
}
