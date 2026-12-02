package com.carddemo.batch.schedule;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.batch.BatchServiceApplication;
import com.carddemo.batch.batchwindow.BatchWindow;
import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.batch.framework.BatchJobRunner;
import com.carddemo.batch.framework.BatchRunResult;
import com.carddemo.batch.framework.ChainedJobStep;
import com.carddemo.batch.framework.GdgCatalog;
import com.carddemo.batch.framework.RecordFormat;
import com.carddemo.batch.framework.ReturnCode;
import com.carddemo.batch.intcalc.AccountInterestCycles;
import com.carddemo.batch.posttran.PostingServices;
import com.carddemo.batch.utility.SystemOfRecord;
import com.carddemo.common.cobol.ZonedDecimal;
import com.carddemo.common.testsupport.CarddemoPaths;
import com.carddemo.common.testsupport.CarddemoPostgres;
import com.carddemo.dataloader.Dataset;
import com.carddemo.dataloader.Datasets;
import java.io.IOException;
import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.TreeMap;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.batch.core.BatchStatus;
import org.springframework.batch.core.job.JobExecution;
import org.springframework.batch.core.job.JobInstance;
import org.springframework.batch.core.launch.JobOperator;
import org.springframework.batch.core.repository.JobRepository;
import org.springframework.batch.core.step.StepExecution;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.boot.test.context.TestConfiguration;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Primary;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;

/**
 * s4.7 {@code NIGHTLY} (architecture.md §11): the whole chain on the sample data, a mid-chain failure rerun from the
 * failed job through that job's own restart giving the same tables and outputs as an uninterrupted cycle, a job above
 * RC 4 stopping the chain with the CICS files closed, and the advisory lock keeping two cycles apart. The owning
 * services (bulk loads, POSTTRAN postings, INTCALC interest cycles) are stood in for; their own ITs cover them.
 */
@SpringBootTest(classes = {BatchServiceApplication.class, NightlyCycleIT.StandIn.class},
        webEnvironment = SpringBootTest.WebEnvironment.NONE)
class NightlyCycleIT {

    private static final Path DATASETS;
    private static final String CYCLE_DATE = "2022-07-18";
    private static final int POSTED = 30;
    private static final List<String> JOBS = List.of("TRANBKP", "DISCGRP", "POSTTRAN", "INTCALC", "COMBTRAN",
            "CREASTMT", "TRANREPT", "WAITSTEP");
    private static final Map<String, List<String>> GDG_OUTPUTS = Map.of(
            "TRANBKP", List.of("AWS.M2.CARDDEMO.TRANSACT.BKUP"),
            "POSTTRAN", List.of("AWS.M2.CARDDEMO.DALYREJS"),
            "INTCALC", List.of("AWS.M2.CARDDEMO.SYSTRAN"),
            "COMBTRAN", List.of("AWS.M2.CARDDEMO.TRANSACT.COMBINED"),
            "TRANREPT", List.of("AWS.M2.CARDDEMO.TRANSACT.BKUP", "AWS.M2.CARDDEMO.TRANSACT.DALY",
                    "AWS.M2.CARDDEMO.TRANREPT"));

    static {
        try {
            DATASETS = Files.createTempDirectory("carddemo-nightly");
        } catch (IOException e) {
            throw new ExceptionInInitializerError(e);
        }
    }

    @DynamicPropertySource
    static void properties(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "batch");
        registry.add("carddemo.batch.datasets-root", DATASETS::toString);
        // CYCLE_DATE is the monthly cycle date: INTCALC and CREASTMT run
        registry.add("carddemo.batch.schedule.monthly-cycle", () -> "18");
    }

    @TestConfiguration(proxyBeanMethods = false)
    static class StandIn {
        @Bean
        @Primary
        Services services() {
            return new Services();
        }
    }

    /**
     * The owning services as the cycle sees them: the four KSDSs of record by key (REPRO keeps existing keys),
     * POSTTRAN's postings into TRANSACT, and account-service's interest-cycle ledger (one apply per account and month).
     */
    static final class Services implements SystemOfRecord, PostingServices, AccountInterestCycles {
        final Map<Dataset.Table, TreeMap<String, byte[]>> tables = new LinkedHashMap<>();
        final Map<String, Long> xref = new TreeMap<>();
        final Map<String, byte[]> staged = new TreeMap<>();
        final Map<String, Long> postedAccounts = new TreeMap<>();
        final Map<String, BigDecimal> cycles = new TreeMap<>();
        volatile boolean failDeletes;
        volatile boolean duplicateTransactLoad;
        volatile int interestCalls;
        volatile int failOnInterestCall;
        volatile CountDownLatch unloadEntered;
        volatile CountDownLatch unloadRelease;

        static int keyLength(Dataset.Table table) {
            if (table == Datasets.TRANSACTIONS || table == Datasets.DISCLOSURE_GROUPS) {
                return 16;
            }
            return table == Datasets.ACCOUNTS ? 11 : 17;
        }

        synchronized void reset() throws IOException {
            tables.clear();
            tables.put(Datasets.ACCOUNTS, keyed(Datasets.ACCOUNTS, sample("acctdata.txt", 300)));
            tables.put(Datasets.TRAN_CAT_BALANCES, keyed(Datasets.TRAN_CAT_BALANCES, sample("tcatbal.txt", 50)));
            tables.put(Datasets.DISCLOSURE_GROUPS, keyed(Datasets.DISCLOSURE_GROUPS, sample("discgrp.txt", 50)));
            List<byte[]> earlier = new ArrayList<>();
            List<byte[]> daily = sample("dailytran.txt", 350);
            for (int i = 0; i < 5; i++) {
                earlier.add(withId(daily.get(daily.size() - 1 - i), String.format("9999000000000%03d", i)));
            }
            tables.put(Datasets.TRANSACTIONS, keyed(Datasets.TRANSACTIONS, earlier));
            xref.clear();
            for (byte[] record : sample("cardxref.txt", 50)) {
                xref.put(text(record, 0, 16), Long.parseLong(text(record, 25, 11)));
            }
            postedAccounts.clear();
            cycles.clear();
            failDeletes = false;
            duplicateTransactLoad = false;
            interestCalls = 0;
            failOnInterestCall = 0;
            unloadEntered = null;
            unloadRelease = null;
        }

        private static TreeMap<String, byte[]> keyed(Dataset.Table table, List<byte[]> records) {
            TreeMap<String, byte[]> rows = new TreeMap<>();
            records.forEach(r -> rows.put(text(r, 0, keyLength(table)), r));
            return rows;
        }

        /** Every table, ledger and posting the cycle changed, as comparable text. */
        synchronized Map<String, Object> state() {
            Map<String, Object> state = new LinkedHashMap<>();
            tables.forEach((table, rows) -> {
                List<String> records = new ArrayList<>();
                rows.values().forEach(r -> records.add(new String(r, StandardCharsets.ISO_8859_1)));
                state.put(table.qualified(), records);
            });
            state.put("posted accounts", new TreeMap<>(postedAccounts));
            state.put("interest cycles", new TreeMap<>(cycles));
            return state;
        }

        @Override
        public synchronized Result load(Dataset.Table table, List<byte[]> records) {
            if (table == Datasets.TRANSACTIONS && duplicateTransactLoad) {
                return new Result(0, List.of(text(records.get(0), 0, 16)));
            }
            TreeMap<String, byte[]> rows = tables.get(table);
            List<String> duplicates = new ArrayList<>();
            int inserted = 0;
            for (byte[] record : records) {
                String key = text(record, 0, keyLength(table));
                if (rows.putIfAbsent(key, record) == null) {
                    inserted++;
                } else {
                    duplicates.add(key);
                }
            }
            return new Result(inserted, duplicates);
        }

        @Override
        public List<byte[]> unload(Dataset.Table table) {
            CountDownLatch entered = unloadEntered;
            if (entered != null && table == Datasets.TRAN_CAT_BALANCES) {
                entered.countDown();
                try {
                    unloadRelease.await(30, TimeUnit.SECONDS);
                } catch (InterruptedException e) {
                    Thread.currentThread().interrupt();
                    throw new IllegalStateException(e);
                }
            }
            synchronized (this) {
                return List.copyOf(tables.get(table).values());
            }
        }

        @Override
        public synchronized int delete(Dataset.Table table, List<byte[]> records) {
            if (failDeletes) {
                throw new IllegalStateException("transaction-service unavailable");
            }
            int deleted = 0;
            for (byte[] record : records) {
                deleted += tables.get(table).remove(text(record, 0, keyLength(table))) == null ? 0 : 1;
            }
            return deleted;
        }

        @Override
        public synchronized int truncate(Dataset.Table table) {
            int rows = tables.get(table).size();
            tables.get(table).clear();
            return rows;
        }

        @Override
        public synchronized Optional<CardAccount> cardAccount(String cardNum) {
            Long acct = xref.get(cardNum);
            return acct == null ? Optional.empty() : Optional.of(new CardAccount(acct, true,
                    new BigDecimal("99999999.99"), BigDecimal.ZERO, BigDecimal.ZERO, "2099-12-31"));
        }

        @Override
        public synchronized Optional<Long> postedAccount(String tranId) {
            return Optional.ofNullable(postedAccounts.get(tranId));
        }

        @Override
        public synchronized void postTransaction(Posting posting) {
            byte[] record = staged.get(posting.tranId()).clone();
            byte[] procTs = String.format("%-26s", posting.procTs()).getBytes(StandardCharsets.ISO_8859_1);
            System.arraycopy(procTs, 0, record, 304, 26);
            tables.get(Datasets.TRANSACTIONS).putIfAbsent(posting.tranId(), record);
        }

        @Override
        public synchronized void postAccount(String tranId, long acctId, BigDecimal amt) {
            postedAccounts.putIfAbsent(tranId, acctId);
        }

        @Override
        public synchronized BigDecimal apply(long acctId, String parmDate, BigDecimal totalInterest) {
            if (++interestCalls == failOnInterestCall) {
                throw new IllegalStateException("account-service unavailable");
            }
            return cycles.computeIfAbsent(acctId + "/" + parmDate.substring(0, 6), k -> totalInterest);
        }
    }

    @Autowired
    BatchJobRunner runner;

    @Autowired
    Services services;

    @Autowired
    JdbcTemplate jdbc;

    @Autowired
    GdgCatalog catalog;

    @Autowired
    BatchWindow window;

    @Autowired
    JobRepository repository;

    private Path inputs;

    @Autowired
    JobOperator jobOperator;

    /** A cycle a failed test left behind would hold every later cycle: abandon it, as an operator would. */
    @BeforeEach
    void setUp() throws Exception {
        for (JobInstance instance : repository.getJobInstances(NightlyCycleJobConfiguration.JOB, 0, 100)) {
            JobExecution last = repository.getLastJobExecution(instance);
            if (last != null && last.getStatus() == BatchStatus.FAILED) {
                jobOperator.abandon(last);
            }
        }
        services.reset();
        inputs = Files.createTempDirectory(DATASETS, "inputs");
        for (String file : List.of("cardxref.txt", "custdata.txt", "trantype.txt", "trancatg.txt", "discgrp.txt")) {
            Files.copy(CarddemoPaths.find("app/data/ASCII/" + file), inputs.resolve(file));
        }
    }

    /** One data-loader staging of the first {@link #POSTED} DALYTRAN.PS records, as data-loader stages it. */
    long stage() throws IOException {
        long instance = jdbc.queryForObject("select nextval('batch.batch_job_instance_seq')", Long.class);
        jdbc.update("insert into batch.batch_job_instance (job_instance_id, version, job_name, job_key) "
                + "values (?, 0, 'POSTTRAN', ?)", instance, "data-loader:DALYTRAN:" + instance);
        jdbc.update("insert into batch.dalytran_staging (job_instance_id, code_page) values (?, 'ASCII')", instance);
        List<byte[]> daily = sample("dailytran.txt", 350);
        for (int i = 0; i < POSTED; i++) {
            byte[] r = daily.get(i);
            services.staged.put(text(r, 0, 16), r);
            jdbc.update("insert into batch.dalytran_input (job_instance_id, record_seq, raw_record, dalytran_id, "
                    + "type_cd, cat_cd, source, description, amt, merchant_id, merchant_name, merchant_city, "
                    + "merchant_zip, card_num, orig_ts, proc_ts) values (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
                    instance, i + 1, r, text(r, 0, 16), text(r, 16, 2), Short.parseShort(text(r, 18, 4)),
                    text(r, 22, 10).strip(), text(r, 32, 100).strip(), ZonedDecimal.decode(text(r, 132, 11), 2, true),
                    Long.parseLong(text(r, 143, 9)), text(r, 152, 50).strip(), text(r, 202, 50).strip(),
                    text(r, 252, 10).strip(), text(r, 262, 16), text(r, 278, 26), text(r, 304, 26));
        }
        return instance;
    }

    BatchRunResult cycle(long staging) {
        return cycle(staging, CYCLE_DATE);
    }

    BatchRunResult cycle(long staging, String cycleDate) {
        Map<String, String> params = new LinkedHashMap<>();
        params.put(NightlyCycleJobConfiguration.CYCLE_DATE, cycleDate);
        params.put(NightlyCycleJobConfiguration.DALYTRAN_INSTANCE, Long.toString(staging));
        params.put("CURRENT-DATE", "2022-07-18T00:00:00");
        params.put("RUN-TIMESTAMP", "2022-07-18T01:00:00");
        params.put("START-DATE", "2022-01-01");
        params.put("END-DATE", "2022-12-31");
        params.put(NightlyCycleJobConfiguration.WAIT, "00000000");
        Map<String, String> dds = new LinkedHashMap<>();
        NightlyCycleScheduler.INPUT_FILES.forEach((dd, file) -> dds.put(dd, inputs.resolve(file).toString()));
        return runner.run(new BatchCommandLine("NIGHTLY", null, params, dds, null));
    }

    /** The final tables and every output dataset of the cycle (GDG generations and the statement files). */
    Map<String, Object> outcome(JobInstance cycle) throws IOException {
        Map<String, Object> outcome = new LinkedHashMap<>(services.state());
        for (String job : JOBS) {
            StepExecution step = repository.getLastStepExecution(cycle, job);
            assertThat(step.getStatus()).as(job).isEqualTo(BatchStatus.COMPLETED);
            assertThat(ReturnCode.of(step)).as(job + " RC").isLessThanOrEqualTo(ReturnCode.WARNING);
            long child = step.getExecutionContext().getLong(ChainedJobStep.JOB_INSTANCE);
            for (String base : GDG_OUTPUTS.getOrDefault(job, List.of())) {
                Path path = catalog.ownGeneration(base, child).orElseThrow().path();
                outcome.put(job + " " + base, new String(Files.readAllBytes(path), StandardCharsets.ISO_8859_1));
            }
        }
        Path dir = DATASETS.resolve("NIGHTLY").resolve("I" + cycle.getInstanceId());
        for (String file : List.of("STATEMNT.PS", "STATEMNT.HTML")) {
            outcome.put(file, Files.readString(dir.resolve(file), StandardCharsets.ISO_8859_1));
        }
        return outcome;
    }

    Map<String, Object> uninterrupted() throws IOException {
        services.reset();
        BatchRunResult run = cycle(stage());
        assertThat(run.returnCode()).as(String.valueOf(run.notRunReason())).isLessThanOrEqualTo(ReturnCode.WARNING);
        Map<String, Object> outcome = outcome(run.execution().getJobInstance());
        services.reset();
        return outcome;
    }

    int executions(JobInstance cycle, String job) {
        long child = repository.getLastStepExecution(cycle, job).getExecutionContext()
                .getLong(ChainedJobStep.JOB_INSTANCE);
        return repository.getJobExecutions(repository.getJobInstance(child)).size();
    }

    List<String> stepsOfLastExecution(JobInstance cycle, String job) {
        long child = repository.getLastStepExecution(cycle, job).getExecutionContext()
                .getLong(ChainedJobStep.JOB_INSTANCE);
        JobExecution last = repository.getLastJobExecution(repository.getJobInstance(child));
        return last.getStepExecutions().stream().map(StepExecution::getStepName).sorted().toList();
    }

    @Test
    void theNightlyChainRunsEveryJobAtOrBelowRc4AndReopensTheFiles() throws IOException {
        BatchRunResult run = cycle(stage());

        assertThat(run.returnCode()).as(String.valueOf(run.notRunReason())).isLessThanOrEqualTo(ReturnCode.WARNING);
        JobInstance cycle = run.execution().getJobInstance();
        assertThat(run.execution().getStepExecutions().stream().map(StepExecution::getStepName).toList())
                .containsExactly("CLCIFIL", "TRANBKP", "DISCGRP", "POSTTRAN", "INTCALCI", "INTCALC", "COMBTRAN",
                        "CREASTMI", "CREASTMT", "TRANREPT", "WAITSTEP", "OPCIFIL");
        Map<String, Object> outcome = outcome(cycle);
        assertThat(window.closedFiles()).isEmpty();
        // the 5 earlier transactions (backed up, then combined back), the 30 posted and INTCALC's interest
        @SuppressWarnings("unchecked")
        List<String> transact = (List<String>) outcome.get(Datasets.TRANSACTIONS.qualified());
        assertThat(transact.size()).isGreaterThan(5 + POSTED);
        assertThat(services.postedAccounts).hasSize(POSTED);
        assertThat(services.cycles).isNotEmpty();
        assertThat((String) outcome.get("STATEMNT.PS")).isNotEmpty();
        assertThat(jdbc.queryForObject("select posttran_job_instance_id from batch.dalytran_staging "
                + "where job_instance_id = ?", Long.class, Long.parseLong(run.execution().getJobParameters()
                .getString(NightlyCycleJobConfiguration.DALYTRAN_INSTANCE))))
                .isEqualTo(repository.getLastStepExecution(cycle, "POSTTRAN").getExecutionContext()
                        .getLong(ChainedJobStep.JOB_INSTANCE));
    }

    @Test
    void intcalcAndCreastmtRunOnTheMonthlyCycleDateOnlyAndAreSkippedWithRc0OnLaterNights() throws IOException {
        BatchRunResult monthly = cycle(stage());

        assertThat(monthly.returnCode()).as(String.valueOf(monthly.notRunReason()))
                .isLessThanOrEqualTo(ReturnCode.WARNING);
        JobInstance first = monthly.execution().getJobInstance();
        for (String job : List.of("INTCALC", "CREASTMT")) {
            assertThat(repository.getLastStepExecution(first, job).getExecutionContext()
                    .containsKey(ChainedJobStep.JOB_INSTANCE)).as(job + " ran").isTrue();
        }
        assertThat(services.cycles).isNotEmpty();

        services.reset();
        BatchRunResult later = cycle(stage(), "2022-07-19");

        assertThat(later.returnCode()).as(String.valueOf(later.notRunReason())).isLessThanOrEqualTo(ReturnCode.WARNING);
        JobInstance next = later.execution().getJobInstance();
        for (String job : List.of("INTCALC", "CREASTMT")) {
            StepExecution step = repository.getLastStepExecution(next, job);
            assertThat(step.getStatus()).as(job).isEqualTo(BatchStatus.COMPLETED);
            assertThat(ReturnCode.of(step)).as(job + " RC").isEqualTo(ReturnCode.NORMAL);
            assertThat(step.getExecutionContext().containsKey(ChainedJobStep.JOB_INSTANCE)).as(job + " ran").isFalse();
        }
        assertThat(services.interestCalls).isZero();
        assertThat(services.cycles).isEmpty();
        assertThat(services.postedAccounts).hasSize(POSTED);
        @SuppressWarnings("unchecked")
        List<String> transact = (List<String>) services.state().get(Datasets.TRANSACTIONS.qualified());
        assertThat(transact).hasSize(5 + POSTED);
        assertThat(repository.getLastStepExecution(next, "TRANREPT").getStatus()).isEqualTo(BatchStatus.COMPLETED);
        assertThat(window.closedFiles()).isEmpty();
    }

    @Test
    void intcalcFailingMidStep15IsRerunFromItsSnapshotToTheSameTablesAndOutputs() throws IOException {
        Map<String, Object> expected = uninterrupted();
        long staging = stage();
        services.failOnInterestCall = 3;

        BatchRunResult failed = cycle(staging);

        assertThat(failed.returnCode()).isEqualTo(ReturnCode.ABEND);
        assertThat(failed.execution().getStatus()).isEqualTo(BatchStatus.FAILED);
        JobInstance cycle = failed.execution().getJobInstance();
        assertThat(repository.getLastStepExecution(cycle, "INTCALC").getStatus()).isEqualTo(BatchStatus.FAILED);
        assertThat(repository.getLastStepExecution(cycle, "COMBTRAN")).isNull();
        assertThat(repository.getLastStepExecution(cycle, "OPCIFIL")).isNull();
        assertThat(window.closedFiles()).containsAll(BatchWindow.FILES);
        // the scheduler holds the next cycle until this one is rerun
        BatchRunResult next = cycle(stage());
        assertThat(next.execution()).isNull();
        assertThat(next.notRunReason()).contains("ended FAILED: rerun it (or abandon it) before a new cycle");

        services.failOnInterestCall = 0;
        BatchRunResult rerun = cycle(staging);

        assertThat(rerun.returnCode()).as(String.valueOf(rerun.notRunReason())).isLessThanOrEqualTo(ReturnCode.WARNING);
        assertThat(rerun.execution().getJobInstance().getInstanceId()).isEqualTo(cycle.getInstanceId());
        assertThat(rerun.execution().getStepExecutions().stream().map(StepExecution::getStepName).toList())
                .startsWith("CLCIFIL", "INTCALC", "COMBTRAN");
        assertThat(executions(cycle, "TRANBKP")).isEqualTo(1);
        assertThat(executions(cycle, "POSTTRAN")).isEqualTo(1);
        assertThat(executions(cycle, "INTCALC")).isEqualTo(2);
        assertThat(stepsOfLastExecution(cycle, "INTCALC")).containsExactly("STEP15");
        assertThat(outcome(cycle)).isEqualTo(expected);
        assertThat(window.closedFiles()).isEmpty();
    }

    @Test
    void tranbkpFailingInItsDeleteIsRerunFromTheDeleteToTheSameTablesAndOutputs() throws IOException {
        Map<String, Object> expected = uninterrupted();
        long staging = stage();
        services.failDeletes = true;

        BatchRunResult failed = cycle(staging);

        assertThat(failed.returnCode()).isEqualTo(ReturnCode.ABEND);
        JobInstance cycle = failed.execution().getJobInstance();
        assertThat(repository.getLastStepExecution(cycle, "DISCGRP")).isNull();
        assertThat(window.closedFiles()).containsAll(BatchWindow.FILES);

        services.failDeletes = false;
        BatchRunResult rerun = cycle(staging);

        assertThat(rerun.returnCode()).as(String.valueOf(rerun.notRunReason())).isLessThanOrEqualTo(ReturnCode.WARNING);
        assertThat(executions(cycle, "TRANBKP")).isEqualTo(2);
        assertThat(stepsOfLastExecution(cycle, "TRANBKP")).containsExactly("STEP05", "STEP10");
        assertThat(outcome(cycle)).isEqualTo(expected);
        assertThat(window.closedFiles()).isEmpty();
    }

    @Test
    void aJobEndingAboveRc4StopsTheChainAndTheRerunResubmitsIt() throws IOException {
        Map<String, Object> expected = uninterrupted();
        long staging = stage();
        services.duplicateTransactLoad = true;

        BatchRunResult failed = cycle(staging);

        JobInstance cycle = failed.execution().getJobInstance();
        StepExecution combtran = repository.getLastStepExecution(cycle, "COMBTRAN");
        assertThat(combtran.getStatus()).isEqualTo(BatchStatus.FAILED);
        assertThat(ReturnCode.of(combtran)).isEqualTo(ReturnCode.ERROR);
        assertThat(repository.getLastStepExecution(cycle, "CREASTMT")).isNull();
        assertThat(window.closedFiles()).containsAll(BatchWindow.FILES);

        services.duplicateTransactLoad = false;
        BatchRunResult rerun = cycle(staging);

        assertThat(rerun.returnCode()).as(String.valueOf(rerun.notRunReason())).isLessThanOrEqualTo(ReturnCode.WARNING);
        long resubmitted = repository.getLastStepExecution(cycle, "COMBTRAN").getExecutionContext()
                .getLong(ChainedJobStep.JOB_INSTANCE);
        assertThat(resubmitted).isNotEqualTo(combtran.getExecutionContext().getLong(ChainedJobStep.JOB_INSTANCE));
        assertThat(repository.getLastJobExecution(repository.getJobInstance(resubmitted)).getJobParameters()
                .getString(ChainedJobStep.ATTEMPT)).isEqualTo("2");
        assertThat(outcome(cycle)).isEqualTo(expected);
    }

    @Test
    void aWrongOrAlreadyPostedStagingIsRefusedBeforeAnyFileIsClosed() throws IOException {
        BatchRunResult unknown = cycle(999_999_999L);

        assertThat(unknown.execution()).isNull();
        assertThat(unknown.notRunReason()).contains("is not a data-loader DALYTRAN staging instance");
        assertThat(window.closedFiles()).isEmpty();

        long staging = stage();
        assertThat(cycle(staging).returnCode()).isLessThanOrEqualTo(ReturnCode.WARNING);
        services.reset();
        Map<String, String> params = new LinkedHashMap<>();
        params.put(NightlyCycleJobConfiguration.CYCLE_DATE, "2022-07-19");
        params.put(NightlyCycleJobConfiguration.DALYTRAN_INSTANCE, Long.toString(staging));
        Map<String, String> dds = new LinkedHashMap<>();
        NightlyCycleScheduler.INPUT_FILES.forEach((dd, file) -> dds.put(dd, inputs.resolve(file).toString()));
        BatchRunResult posted = runner.run(new BatchCommandLine("NIGHTLY", null, params, dds, null));

        assertThat(posted.execution()).isNull();
        assertThat(posted.notRunReason()).contains("was already claimed by POSTTRAN");
        assertThat(window.closedFiles()).isEmpty();
    }

    @Test
    void theAdvisoryLockKeepsASecondCycleFromOverlappingTheFirst() throws Exception {
        long first = stage();
        services.unloadEntered = new CountDownLatch(1);
        services.unloadRelease = new CountDownLatch(1);
        CompletableFuture<BatchRunResult> running = CompletableFuture.supplyAsync(() -> cycle(first));
        assertThat(services.unloadEntered.await(60, TimeUnit.SECONDS)).isTrue();

        BatchRunResult overlapping = cycle(stage());

        assertThat(overlapping.execution()).isNull();
        assertThat(overlapping.returnCode()).isEqualTo(ReturnCode.ABEND);
        assertThat(overlapping.notRunReason()).contains("cycle lock");
        services.unloadRelease.countDown();
        BatchRunResult done = running.get(120, TimeUnit.SECONDS);
        assertThat(done.returnCode()).as(String.valueOf(done.notRunReason())).isLessThanOrEqualTo(ReturnCode.WARNING);

        services.reset();
        BatchRunResult second = cycle(stage());
        assertThat(second.returnCode()).as(String.valueOf(second.notRunReason()))
                .isLessThanOrEqualTo(ReturnCode.WARNING);
    }

    static List<byte[]> sample(String file, int lrecl) throws IOException {
        return RecordFormat.LS.read(Files.readAllBytes(CarddemoPaths.find("app/data/ASCII/" + file)), lrecl);
    }

    static String text(byte[] record, int offset, int length) {
        return new String(record, offset, length, StandardCharsets.ISO_8859_1);
    }

    static byte[] withId(byte[] record, String id) {
        byte[] copy = record.clone();
        System.arraycopy(id.getBytes(StandardCharsets.ISO_8859_1), 0, copy, 0, 16);
        return copy;
    }
}
