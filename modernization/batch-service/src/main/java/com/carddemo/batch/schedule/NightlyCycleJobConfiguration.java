package com.carddemo.batch.schedule;

import com.carddemo.batch.batchwindow.BatchWindow;
import com.carddemo.batch.batchwindow.BatchWindowJobConfiguration;
import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.batch.framework.BatchCycleLock;
import com.carddemo.batch.framework.ChainedJobStep;
import com.carddemo.batch.framework.GdgCatalog;
import com.carddemo.batch.framework.JclJobs;
import com.carddemo.batch.framework.RecordFormat;
import com.carddemo.batch.framework.ReturnCode;
import com.carddemo.batch.tranrept.TranReptJobConfiguration;
import com.carddemo.batch.utility.JobFiles;
import com.carddemo.batch.utility.SystemOfRecord;
import com.carddemo.common.traceability.CobolSource;
import com.carddemo.dataloader.Dataset;
import com.carddemo.dataloader.Datasets;
import java.io.ByteArrayOutputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.time.LocalDate;
import java.time.format.DateTimeFormatter;
import java.time.format.DateTimeParseException;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import javax.sql.DataSource;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.batch.core.BatchStatus;
import org.springframework.batch.core.job.Job;
import org.springframework.batch.core.job.JobExecution;
import org.springframework.batch.core.job.JobInstance;
import org.springframework.batch.core.job.parameters.InvalidJobParametersException;
import org.springframework.batch.core.job.parameters.JobParameters;
import org.springframework.batch.core.launch.JobOperator;
import org.springframework.batch.core.repository.JobRepository;
import org.springframework.batch.core.step.StepContribution;
import org.springframework.batch.core.step.StepExecution;
import org.springframework.batch.infrastructure.item.ExecutionContext;
import org.springframework.batch.infrastructure.repeat.RepeatStatus;
import org.springframework.beans.factory.annotation.Qualifier;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.scheduling.annotation.EnableScheduling;

/**
 * Job {@code NIGHTLY}: the nightly flow of app/scheduler/CardDemo.ca7 and CardDemo.controlm as one chain (d-scheduler,
 * architecture.md §11):
 * <pre>
 * CLCIFIL   CLOSEFIL: the CICS files stay closed for the whole cycle
 * TRANBKP   TRANSACT -> TRANSACT.BKUP(+1), TRANSACT emptied
 * DISCGRP   disclosure groups refreshed from DD DISCGRP
 * POSTTRAN  the DALYTRAN staging DALYTRAN-INSTANCE (explicit) posted; rejects -> DALYREJS(+1); NONE: skipped RC 0
 * INTCALC   monthly cycle date only; PARM-DATE = CYCLE-DATE; TCATBALF / ACCTFILE as POSTTRAN left them -> SYSTRAN(+1)
 * COMBTRAN  BKUP(0) + SYSTRAN(0) (DUMMY when INTCALC did not run) -> TRANSACT.COMBINED(+1) -> TRANSACT
 * CREASTMT  monthly cycle date only; statements of the combined TRANSACT
 * TRANREPT  transaction report for START-DATE..END-DATE
 * WAITSTEP  POSTTRAN -> WAITSTEP -> OPENFIL (CardDemo.ca7)
 * OPCIFIL   OPENFIL: only after every job ended RC 4 or less
 * </pre>
 * Each job runs as its own job instance ({@link ChainedJobStep}); a job that abends or ends above RC 4 stops the chain
 * with the files still closed. INTCALC and CREASTMT run only when {@code CYCLE-DATE} is the {@link MonthlyCycleCalendar}
 * cycle date; on other nights they are skipped with RC 0 (INTCALC charges interest once per cycle month).
 * {@code DALYTRAN-INSTANCE=NONE} runs the cycle with nothing to post: POSTTRAN is skipped with RC 0, as an empty
 * DALYTRAN posts nothing on z/OS, and every other job runs as usual. Launching the same {@code CYCLE-DATE} and
 * {@code DALYTRAN-INSTANCE} again reruns the cycle from the failed job through that job's own restart. A
 * {@code CYCLE-DATE} has one cycle: a new cycle for a date that already has one is refused, whatever its staging. A new
 * cycle is refused while an earlier one is failed, and {@link BatchCycleLock} keeps two cycles from running at once.
 * <p>
 * KSDS inputs a job reads after an earlier job of the cycle rewrote them (TCATBALF and ACCTDATA after POSTTRAN,
 * TRANSACT after COMBTRAN) are unloaded from their owning services into the cycle's directory just before that job.
 * The rest (XREFFILE, CUSTFILE, TRANTYPE, TRANCATG, DISCGRP) no job of the cycle writes; they are DDs of the cycle.
 */
@Configuration(proxyBeanMethods = false)
@EnableScheduling
@CobolSource(program = "CLOSEFIL", note = "CardDemo.ca7 SCHID 030: CLOSEFIL -> ... -> POSTTRAN -> WAITSTEP -> OPENFIL")
public class NightlyCycleJobConfiguration {

    public static final String JOB = "NIGHTLY";
    public static final String CYCLE_DATE = "CYCLE-DATE";
    public static final String DALYTRAN_INSTANCE = "DALYTRAN-INSTANCE";
    /** {@code DALYTRAN-INSTANCE} of a cycle with no DALYTRAN staging to post. */
    public static final String NO_DALYTRAN = "NONE";
    public static final String WAIT = "WAIT";
    /** Identifying parameter of each job the cycle runs: the cycle's job instance. */
    public static final String CYCLE = "CYCLE";
    /** Pass-through parameters that fix a job's clock (identifying in the job too). */
    static final List<String> CLOCKS = List.of("CURRENT-DATE", "RUN-TIMESTAMP");
    static final List<String> INPUT_DDS = List.of("XREFFILE", "CUSTFILE", "TRANTYPE", "TRANCATG", "DISCGRP");
    /** WAITSTEP.jcl SYSIN: 00003600 hundredths of a second. */
    static final String DEFAULT_WAIT = "00003600";
    private static final Logger log = LoggerFactory.getLogger(NightlyCycleJobConfiguration.class);

    @Bean
    BatchCycleLock batchCycleLock(DataSource dataSource) {
        return new BatchCycleLock(dataSource, Set.of(JOB));
    }

    @Bean
    Job nightlyJob(JclJobs jcl, JobOperator jobOperator, BatchWindow window, SystemOfRecord tables, GdgCatalog catalog,
                   JdbcTemplate jdbc, MonthlyCycleCalendar calendar,
                   @Value("${carddemo.batch.datasets-root}") Path datasetsRoot,
                   @Qualifier("tranBkpJob") Job tranbkp, @Qualifier("discGrpJob") Job discgrp,
                   @Qualifier("postTranJob") Job posttran, @Qualifier("intCalcJob") Job intcalc,
                   @Qualifier("combTranJob") Job combtran, @Qualifier("creastmtJob") Job creastmt,
                   @Qualifier("tranreptJob") Job tranrept, @Qualifier("waitStepJob") Job waitstep) {
        Cycle cycle = new Cycle(datasetsRoot, tables, jcl.jobRepository(), catalog, calendar);
        return jcl.job(JOB)
                .validator(parameters -> validate(jcl, jdbc, parameters))
                .start(BatchWindowJobConfiguration.closeFiles(jcl, window))
                .next(new ChainedJobStep(jcl, jobOperator, tranbkp, s -> cycle.command(s, tranbkp)))
                .next(new ChainedJobStep(jcl, jobOperator, discgrp, s -> cycle.discgrp(s, discgrp)))
                .next(new ChainedJobStep(jcl, jobOperator, posttran, s -> cycle.posttran(s, posttran), cycle::noDalytran))
                .next(jcl.tasklet("INTCALCI", (contribution, context) -> cycle.intcalcInputs(contribution)).build())
                .next(new ChainedJobStep(jcl, jobOperator, intcalc, s -> cycle.intcalc(s, intcalc), cycle::notMonthly))
                .next(new ChainedJobStep(jcl, jobOperator, combtran, s -> cycle.combtran(s, combtran)))
                .next(jcl.tasklet("CREASTMI", (contribution, context) -> cycle.statementInputs(contribution)).build())
                .next(new ChainedJobStep(jcl, jobOperator, creastmt, s -> cycle.creastmt(s, creastmt), cycle::notMonthly))
                .next(new ChainedJobStep(jcl, jobOperator, tranrept, s -> cycle.tranrept(s, tranrept)))
                .next(new ChainedJobStep(jcl, jobOperator, waitstep, s -> cycle.waitstep(s, waitstep)))
                .next(BatchWindowJobConfiguration.openFiles(jcl, window))
                .build();
    }

    private static boolean isIsoDate(String value) {
        try {
            LocalDate.parse(value);
            return value.matches("\\d{4}-\\d{2}-\\d{2}");
        } catch (DateTimeParseException e) {
            return false;
        }
    }

    static void validate(JclJobs jcl, JdbcTemplate jdbc, JobParameters parameters)
            throws InvalidJobParametersException {
        try {
            String cycleDate = String.valueOf(parameters.getString(CYCLE_DATE));
            if (!cycleDate.matches("\\d{4}-\\d{2}-\\d{2}")) {
                throw new DateTimeParseException("not yyyy-mm-dd", cycleDate, 0);
            }
            LocalDate.parse(cycleDate);
        } catch (DateTimeParseException e) {
            throw new InvalidJobParametersException(CYCLE_DATE + " must be the business date, yyyy-mm-dd: "
                    + parameters.getString(CYCLE_DATE));
        }
        String instance = parameters.getString(DALYTRAN_INSTANCE);
        if (instance == null || !(instance.equals(NO_DALYTRAN) || instance.matches("[0-9]{1,18}"))) {
            throw new InvalidJobParametersException(DALYTRAN_INSTANCE + " (the data-loader DALYTRAN staging POSTTRAN "
                    + "posts, or " + NO_DALYTRAN + " when nothing is staged) is required: " + instance);
        }
        String codePage = parameters.getString("CODEPAGE");
        if (codePage != null && !codePage.equals("ASCII")) {
            throw new InvalidJobParametersException("CODEPAGE: the cycle reads the services' KSDS unloads, ASCII only");
        }
        String wait = parameters.getString(WAIT);
        if (wait != null && !wait.matches("[0-9]{8}")) {
            throw new InvalidJobParametersException(WAIT + " must be 8 digits of hundredths of a second: " + wait);
        }
        for (String name : CLOCKS) {
            String value = parameters.getString(name);
            try {
                if (value != null && (java.time.LocalDateTime.parse(value).getYear() < 0
                        || java.time.LocalDateTime.parse(value).getYear() > 9999)) {
                    throw new InvalidJobParametersException(name + " year must fit the 4-digit DB2 timestamp: " + value);
                }
            } catch (DateTimeParseException e) {
                throw new InvalidJobParametersException(name + " must be an ISO local date-time (2022-07-18T00:00:00): "
                        + value);
            }
        }
        for (String name : List.of(TranReptJobConfiguration.START_DATE, TranReptJobConfiguration.END_DATE)) {
            String value = parameters.getString(name);
            if (value != null && !isIsoDate(value)) {
                throw new InvalidJobParametersException(name + " must be yyyy-mm-dd: " + value);
            }
        }
        jcl.requiredDds(INPUT_DDS.toArray(String[]::new)).validate(parameters);
        checkNoFailedCycle(jcl.jobRepository(), parameters);
        checkOneCyclePerDate(jcl.jobRepository(), jdbc, parameters);
        checkStaging(jcl.jobRepository(), jdbc, parameters);
    }

    /**
     * POSTTRAN's staging is checked before CLOSEFIL and TRANBKP run: a new cycle needs a staging that exists and that
     * no POSTTRAN has claimed, so a wrong {@code DALYTRAN-INSTANCE} is refused before anything is closed or reset.
     */
    static void checkStaging(JobRepository repository, JdbcTemplate jdbc, JobParameters parameters)
            throws InvalidJobParametersException {
        if (NO_DALYTRAN.equals(parameters.getString(DALYTRAN_INSTANCE))) {
            return;
        }
        long staging = Long.parseLong(parameters.getString(DALYTRAN_INSTANCE));
        List<Map<String, Object>> rows = jdbc.queryForList("select posttran_job_instance_id from "
                + "batch.dalytran_staging where job_instance_id = ?", staging);
        if (repository.getJobInstance(JOB, parameters) != null) {
            return; // a rerun: POSTTRAN either completed (and is skipped) or restarts against its own claim
        }
        if (rows.isEmpty()) {
            throw new InvalidJobParametersException(DALYTRAN_INSTANCE + " " + staging
                    + " is not a data-loader DALYTRAN staging instance");
        }
        if (rows.get(0).get("posttran_job_instance_id") != null) {
            throw new InvalidJobParametersException("DALYTRAN staging " + staging + " was already claimed by POSTTRAN "
                    + "job instance " + rows.get(0).get("posttran_job_instance_id") + ": it is not posted again");
        }
    }

    /**
     * One cycle per business date, as CA-7 schedules one occurrence of the cycle a day: a new cycle whose
     * {@code CYCLE-DATE} another cycle instance already has (complete, failed or abandoned, with any staging) is
     * refused, so a second trigger for the date neither posts nor charges interest again. A rerun is not refused.
     */
    @CobolSource(program = "CLOSEFIL", note = "CardDemo.ca7 SCHID 030: one occurrence of the nightly cycle per day")
    static void checkOneCyclePerDate(JobRepository repository, JdbcTemplate jdbc, JobParameters parameters)
            throws InvalidJobParametersException {
        if (repository.getJobInstance(JOB, parameters) != null) {
            return;
        }
        String date = parameters.getString(CYCLE_DATE);
        for (Map.Entry<Long, String> cycle : cyclesOf(jdbc, date).entrySet()) {
            JobExecution last = repository.getLastJobExecution(repository.getJobInstance(cycle.getKey()));
            throw new InvalidJobParametersException(CYCLE_DATE + " " + date + " already has cycle instance "
                    + cycle.getKey() + " (" + cycle.getValue() + "): a business date is cycled once; its identifying "
                    + "parameters: " + (last == null ? "" : last.getJobParameters().getIdentifyingParameters()));
        }
    }

    /** The NIGHTLY instances whose identifying {@code CYCLE-DATE} is {@code date}, with their latest status. */
    @CobolSource(program = "CLOSEFIL", note = "CardDemo.ca7 SCHID 030: the day's occurrence of the nightly cycle")
    static Map<Long, String> cyclesOf(JdbcTemplate jdbc, String date) {
        Map<Long, String> cycles = new LinkedHashMap<>();
        jdbc.query("select i.job_instance_id, (select x.status from batch.batch_job_execution x "
                + "where x.job_instance_id = i.job_instance_id order by x.job_execution_id desc limit 1) as status "
                + "from batch.batch_job_instance i where i.job_name = ? and exists (select 1 "
                + "from batch.batch_job_execution e join batch.batch_job_execution_params p "
                + "on p.job_execution_id = e.job_execution_id where e.job_instance_id = i.job_instance_id "
                + "and p.parameter_name = ? and p.parameter_value = ? and p.identifying = 'Y') "
                + "order by i.job_instance_id", rs -> {
                    cycles.put(rs.getLong(1), rs.getString(2));
                }, JOB, CYCLE_DATE, date);
        return cycles;
    }

    /**
     * The scheduler holds a new cycle while an earlier one did not complete: rerun it first, or abandon it. The
     * validator runs under {@link BatchCycleLock}, so another instance still {@code STARTED} is one whose process died.
     */
    static void checkNoFailedCycle(JobRepository repository, JobParameters parameters)
            throws InvalidJobParametersException {
        JobInstance own = repository.getJobInstance(JOB, parameters);
        for (JobInstance instance : repository.getJobInstances(JOB, 0, 50)) {
            if (own != null && instance.getInstanceId() == own.getInstanceId()) {
                continue;
            }
            JobExecution last = repository.getLastJobExecution(instance);
            if (last != null && last.getStatus() != BatchStatus.COMPLETED && last.getStatus() != BatchStatus.ABANDONED) {
                throw new InvalidJobParametersException("cycle instance " + instance.getInstanceId() + " ("
                        + last.getJobParameters().getString(CYCLE_DATE) + ") ended " + last.getStatus()
                        + ": rerun it (or abandon it) before a new cycle; its identifying parameters: "
                        + last.getJobParameters().getIdentifyingParameters());
            }
        }
    }

    /** The jobs' EXEC/DD statements for one cycle, and the cycle's unloads. */
    @CobolSource(program = "INTCALC", note = "DD TCATBALF/ACCTFILE/XREFFILE/DISCGRP of the cycle")
    @CobolSource(program = "CREASTMT", note = "DD TRNXFILE/XREFFILE/CUSTFILE/ACCTFILE of the cycle")
    record Cycle(Path datasetsRoot, SystemOfRecord tables, JobRepository repository, GdgCatalog catalog,
                 MonthlyCycleCalendar calendar) {

        static final String MONTHLY_SKIP = "NIGHTLY.MONTHLY-SKIP";

        /**
         * Why INTCALC and CREASTMT do not run this cycle, or null on the monthly cycle date. Decided once per cycle and
         * kept in its execution context, so a rerun under a changed calendar finishes what the cycle started.
         */
        String notMonthly(StepExecution step) {
            JobExecution job = step.getJobExecution();
            ExecutionContext context = job.getExecutionContext();
            if (!context.containsKey(MONTHLY_SKIP)) {
                LocalDate date = LocalDate.parse(param(step, CYCLE_DATE));
                context.putString(MONTHLY_SKIP, calendar.isCycleDate(date) ? "" : CYCLE_DATE + " " + date
                        + " is not the monthly cycle date " + calendar.cycleDate(java.time.YearMonth.from(date))
                        + " (" + calendar.rule() + ")");
                repository.updateExecutionContext(job);
            }
            String skip = context.getString(MONTHLY_SKIP);
            return skip.isEmpty() ? null : skip;
        }

        /**
         * Why POSTTRAN does not run this cycle: {@code DALYTRAN-INSTANCE=NONE}, nothing was staged. CBTRN02C on an
         * empty DALYTRAN reads end of file at once, posts nothing, writes no reject and ends RC 0; the chain skips it
         * with RC 0 (no DALYREJS generation is cataloged).
         */
        @CobolSource(program = "POSTTRAN", note = "STEP15 DALYTRAN empty: nothing posted, RC 0")
        @CobolSource(program = "CBTRN02C", paragraph = "1000-DALYTRAN-GET-NEXT", note = "status 10 on the first read")
        String noDalytran(StepExecution step) {
            return NO_DALYTRAN.equals(param(step, DALYTRAN_INSTANCE)) ? DALYTRAN_INSTANCE + "=" + NO_DALYTRAN
                    + ": no DALYTRAN staging to post" : null;
        }

        Path dir(StepExecution step) {
            return datasetsRoot.resolve(JOB).resolve("I" + step.getJobExecution().getJobInstanceId());
        }

        private static String param(StepExecution step, String name) {
            return step.getJobParameters().getString(name);
        }

        private static String dd(StepExecution step, String dd) {
            return param(step, BatchCommandLine.DD_PREFIX + dd);
        }

        private static Map<String, String> params(StepExecution step, String... passThrough) {
            Map<String, String> params = new LinkedHashMap<>();
            params.put(CYCLE, Long.toString(step.getJobExecution().getJobInstanceId()));
            for (String name : passThrough) {
                String value = param(step, name);
                if (value != null) {
                    params.put(name, value);
                }
            }
            return params;
        }

        BatchCommandLine command(StepExecution step, Job job) {
            return new BatchCommandLine(job.getName(), null, params(step), Map.of(), null);
        }

        BatchCommandLine discgrp(StepExecution step, Job job) {
            return new BatchCommandLine(job.getName(), null, params(step), Map.of("DISCGRP", dd(step, "DISCGRP")),
                    null);
        }

        /**
         * COMBTRAN.jcl SORTIN {@code TRANSACT.BKUP(0)} and {@code SYSTRAN(0)}: the generations this cycle's TRANBKP and
         * INTCALC cataloged, bound by path so a job run outside the cycle cannot become the {@code (0)} it restores.
         * SORTIN2 is an empty file (DD DUMMY) on a night INTCALC is not scheduled.
         */
        @CobolSource(program = "COMBTRAN", note = "STEP05R SORTIN TRANSACT.BKUP(0), SYSTRAN(0) of this cycle")
        BatchCommandLine combtran(StepExecution step, Job job) {
            Map<String, String> dds = new LinkedHashMap<>();
            dds.put("SORTIN", generation(step, "TRANBKP", "AWS.M2.CARDDEMO.TRANSACT.BKUP"));
            dds.put("SORTIN2", ran(step, "INTCALC") ? generation(step, "INTCALC", "AWS.M2.CARDDEMO.SYSTRAN")
                    : dummy(step));
            return new BatchCommandLine(job.getName(), null, params(step), dds, null);
        }

        private boolean ran(StepExecution step, String chainStep) {
            return repository.getLastStepExecution(step.getJobExecution().getJobInstance(), chainStep)
                    .getExecutionContext().containsKey(ChainedJobStep.JOB_INSTANCE);
        }

        private String dummy(StepExecution step) {
            Path empty = dir(step).resolve("SYSTRAN.DUMMY");
            JobFiles.write(empty, new byte[0]);
            return empty.toString();
        }

        private String generation(StepExecution step, String chainStep, String base) {
            StepExecution ran = repository.getLastStepExecution(step.getJobExecution().getJobInstance(), chainStep);
            long instance = ran.getExecutionContext().getLong(ChainedJobStep.JOB_INSTANCE);
            return catalog.ownGeneration(base, instance)
                    .orElseThrow(() -> new IllegalStateException(chainStep + " job instance " + instance
                            + " cataloged no " + base + " generation"))
                    .path().toString();
        }

        @CobolSource(program = "POSTTRAN", note = "DALYTRAN-INSTANCE passed explicitly; DALYREJS(+1)")
        BatchCommandLine posttran(StepExecution step, Job job) {
            Map<String, String> params = params(step, DALYTRAN_INSTANCE, "CURRENT-DATE");
            return new BatchCommandLine(job.getName(), null, params,
                    Map.of("DALYREJS", "AWS.M2.CARDDEMO.DALYREJS(+1)"), null);
        }

        /** INTCALC.jcl {@code PARM='2022071800'}: the cycle's business date as yyyymmdd + 00. */
        @CobolSource(program = "INTCALC", note = "STEP15 EXEC PGM=CBACT04C,PARM='2022071800'")
        BatchCommandLine intcalc(StepExecution step, Job job) {
            String parm = LocalDate.parse(param(step, CYCLE_DATE)).format(DateTimeFormatter.BASIC_ISO_DATE) + "00";
            Path dir = dir(step);
            Map<String, String> dds = new LinkedHashMap<>();
            dds.put("TCATBALF", dir.resolve("TCATBALF.txt").toString());
            dds.put("XREFFILE", dd(step, "XREFFILE"));
            dds.put("ACCTFILE", dir.resolve("ACCTDATA.INTCALC.txt").toString());
            dds.put("DISCGRP", dd(step, "DISCGRP"));
            return new BatchCommandLine(job.getName(), parm, params(step, "RUN-TIMESTAMP"), dds, null);
        }

        BatchCommandLine creastmt(StepExecution step, Job job) {
            Path dir = dir(step);
            Map<String, String> dds = new LinkedHashMap<>();
            dds.put("TRANSACT", dir.resolve("TRANSACT.txt").toString());
            dds.put("XREFFILE", dd(step, "XREFFILE"));
            dds.put("CUSTFILE", dd(step, "CUSTFILE"));
            dds.put("ACCTFILE", dir.resolve("ACCTDATA.CREASTMT.txt").toString());
            dds.put("STMTFILE", dir.resolve("STATEMNT.PS").toString());
            dds.put("HTMLFILE", dir.resolve("STATEMNT.HTML").toString());
            dds.put("SORTOUT", dir.resolve("TRXFL.SEQ").toString());
            return new BatchCommandLine(job.getName(), null, params(step), dds, null);
        }

        BatchCommandLine tranrept(StepExecution step, Job job) {
            Path dir = dir(step);
            Map<String, String> dds = new LinkedHashMap<>();
            dds.put("TRANSACT", dir.resolve("TRANSACT.txt").toString());
            dds.put("CARDXREF", dd(step, "XREFFILE"));
            dds.put("TRANTYPE", dd(step, "TRANTYPE"));
            dds.put("TRANCATG", dd(step, "TRANCATG"));
            dds.put("DATEPARM", dir.resolve("DATEPARM").toString());
            Map<String, String> params = params(step);
            params.put(TranReptJobConfiguration.START_DATE, reportStart(step));
            params.put(TranReptJobConfiguration.END_DATE, reportEnd(step));
            return new BatchCommandLine(job.getName(), null, params, dds, null);
        }

        /** WAITSTEP.jcl {@code //SYSIN DD *}: the in-stream card, {@code WAIT} or the JCL's 00003600. */
        @CobolSource(program = "WAITSTEP", note = "SYSIN DD * 00003600")
        BatchCommandLine waitstep(StepExecution step, Job job) {
            return new BatchCommandLine(job.getName(), null, params(step), Map.of(),
                    String.format("%-80s", orDefault(param(step, WAIT), DEFAULT_WAIT)));
        }

        /** TCATBALF and ACCTDATA as POSTTRAN left them, read by INTCALC (CBACT04C opens both KSDSs). */
        @CobolSource(program = "INTCALC", note = "STEP15 DD TCATBALF, ACCTFILE: the KSDSs POSTTRAN updated")
        RepeatStatus intcalcInputs(StepContribution contribution) {
            StepExecution step = contribution.getStepExecution();
            ReturnCode.set(contribution, ReturnCode.NORMAL);
            if (notMonthly(step) != null) {
                return RepeatStatus.FINISHED;
            }
            Path dir = dir(step);
            unload(Datasets.TRAN_CAT_BALANCES, 50, dir.resolve("TCATBALF.txt"));
            unload(Datasets.ACCOUNTS, 300, dir.resolve("ACCTDATA.INTCALC.txt"));
            return RepeatStatus.FINISHED;
        }

        /** TRANSACT after COMBTRAN and ACCTDATA after INTCALC, read by CREASTMT and TRANREPT, and TRANREPT's DATEPARM. */
        @CobolSource(program = "CREASTMT", note = "STEP010 SORTIN TRANSACT.VSAM.KSDS; STEP040 ACCTFILE")
        @CobolSource(program = "TRANREPT", note = "STEP05R INFILE TRANSACT.VSAM.KSDS; STEP10R DATEPARM")
        RepeatStatus statementInputs(StepContribution contribution) {
            StepExecution step = contribution.getStepExecution();
            Path dir = dir(step);
            unload(Datasets.TRANSACTIONS, 350, dir.resolve("TRANSACT.txt"));
            if (notMonthly(step) == null) {
                unload(Datasets.ACCOUNTS, 300, dir.resolve("ACCTDATA.CREASTMT.txt"));
            }
            JobFiles.write(dir.resolve("DATEPARM"), card(reportStart(step) + " " + reportEnd(step)));
            ReturnCode.set(contribution, ReturnCode.NORMAL);
            return RepeatStatus.FINISHED;
        }

        private void unload(Dataset.Table table, int lrecl, Path file) {
            List<byte[]> records = tables.unload(table);
            ByteArrayOutputStream out = new ByteArrayOutputStream();
            for (byte[] record : records) {
                if (record.length != lrecl) {
                    throw new IllegalStateException(table.qualified() + " unload record of " + record.length
                            + " bytes, LRECL is " + lrecl);
                }
                out.writeBytes(RecordFormat.LS.encode(record, lrecl));
            }
            JobFiles.write(file, out.toByteArray());
            log.info("NIGHTLY: {} unloaded to {} ({} records)", table.qualified(), file, records.size());
        }

        /** TRANREPT's window: {@code START-DATE}/{@code END-DATE}, else the end date's month to date. */
        private static String reportStart(StepExecution step) {
            return orDefault(param(step, TranReptJobConfiguration.START_DATE),
                    LocalDate.parse(reportEnd(step)).withDayOfMonth(1).toString());
        }

        private static String reportEnd(StepExecution step) {
            return orDefault(param(step, TranReptJobConfiguration.END_DATE), param(step, CYCLE_DATE));
        }

        private static String orDefault(String value, String fallback) {
            return value == null ? fallback : value;
        }

        /** An 80-byte card image. */
        private static byte[] card(String text) {
            return String.format("%-80s", text).getBytes(StandardCharsets.US_ASCII);
        }
    }
}
