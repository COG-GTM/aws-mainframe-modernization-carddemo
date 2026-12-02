package com.carddemo.batch.schedule;

import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.batch.framework.BatchJobRunner;
import com.carddemo.batch.framework.BatchRunResult;
import com.carddemo.common.traceability.CobolSource;
import java.nio.file.Path;
import java.time.Clock;
import java.time.LocalDate;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.boot.autoconfigure.condition.ConditionalOnWebApplication;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.scheduling.annotation.Scheduled;
import org.springframework.stereotype.Component;

/**
 * The cron trigger of {@code NIGHTLY} ({@code carddemo.batch.schedule.nightly.cron}, off by default; the CLI trigger is
 * {@code --job=NIGHTLY}). It starts the cycle of today's date for the latest DALYTRAN staging not yet posted, named
 * explicitly as POSTTRAN's {@code DALYTRAN-INSTANCE} ({@code NONE} when nothing is staged: the cycle still runs, with
 * POSTTRAN skipped RC 0, so the month-end INTCALC and CREASTMT are not lost), and the cycle's input DDs from
 * {@code carddemo.batch.schedule.nightly.inputs} (cardxref.txt, custdata.txt, trantype.txt, trancatg.txt,
 * discgrp.txt). It is off in a one-shot {@code --job=} process. It never reruns a failed cycle: an operator does, and until then NIGHTLY refuses new cycles. A second fire on a
 * date that already has a cycle is refused by NIGHTLY (one cycle per {@code CYCLE-DATE}) and posts nothing.
 */
@Component
@ConditionalOnWebApplication
@CobolSource(program = "CLOSEFIL", note = "CardDemo.ca7 SCHID 030 / CardDemo.controlm daily folder: the cycle's start")
public class NightlyCycleScheduler {

    static final Map<String, String> INPUT_FILES = Map.of("XREFFILE", "cardxref.txt", "CUSTFILE", "custdata.txt",
            "TRANTYPE", "trantype.txt", "TRANCATG", "trancatg.txt", "DISCGRP", "discgrp.txt");
    private static final Logger log = LoggerFactory.getLogger(NightlyCycleScheduler.class);

    private final BatchJobRunner runner;
    private final JdbcTemplate jdbc;
    private final Path inputs;
    private final Clock clock;
    private final Map<String, String> cycleParams;

    @Autowired
    public NightlyCycleScheduler(BatchJobRunner runner, JdbcTemplate jdbc,
            @Value("${carddemo.batch.schedule.nightly.inputs:${carddemo.batch.datasets-root}/inputs}") Path inputs) {
        this(runner, jdbc, inputs, Map.of());
    }

    /** @param cycleParams further {@code --param}s of every cycle it starts (e.g. {@code WAIT}) */
    NightlyCycleScheduler(BatchJobRunner runner, JdbcTemplate jdbc, Path inputs, Map<String, String> cycleParams) {
        this.runner = runner;
        this.jdbc = jdbc;
        this.inputs = inputs;
        this.clock = Clock.systemDefaultZone();
        this.cycleParams = Map.copyOf(cycleParams);
    }

    @Scheduled(cron = "${carddemo.batch.schedule.nightly.cron:-}")
    public void trigger() {
        BatchRunResult result = startCycle(LocalDate.now(clock));
        log.info("NIGHTLY cron: RC={} {}", result.returnCode(),
                result.notRunReason() == null ? "" : result.notRunReason());
    }

    /**
     * Starts the cycle of {@code date}, with {@code DALYTRAN-INSTANCE=NONE} when no DALYTRAN staging is left to post.
     * It does not start one when the date already has a cycle (a repeat fire, or a failed cycle an operator reruns),
     * nor while a failed POSTTRAN holds a staging it claimed but did not post, whose balances INTCALC would miss.
     */
    @CobolSource(program = "CLOSEFIL", note = "CardDemo.ca7 SCHID 030: the nightly cycle's daily occurrence")
    @CobolSource(program = "POSTTRAN", note = "CA-7 holds the cycle behind an abended POSTTRAN")
    public BatchRunResult startCycle(LocalDate date) {
        Map<Long, String> cycles = NightlyCycleJobConfiguration.cyclesOf(jdbc, date.toString());
        if (!cycles.isEmpty()) {
            Map.Entry<Long, String> cycle = cycles.entrySet().iterator().next();
            return notStarted(NightlyCycleJobConfiguration.CYCLE_DATE + " " + date + " already has cycle instance "
                    + cycle.getKey() + " (" + cycle.getValue() + "): the cron trigger neither repeats nor reruns it");
        }
        List<Map<String, Object>> held = jdbc.queryForList("select s.job_instance_id, s.posttran_job_instance_id, "
                + "e.status from batch.dalytran_staging s join batch.batch_job_execution e "
                + "on e.job_instance_id = s.posttran_job_instance_id where s.posted_at is null "
                + "and e.job_execution_id = (select max(x.job_execution_id) from batch.batch_job_execution x "
                + "where x.job_instance_id = s.posttran_job_instance_id) "
                + "and e.status not in ('COMPLETED', 'ABANDONED') order by s.job_instance_id limit 1");
        if (!held.isEmpty()) {
            Map<String, Object> row = held.get(0);
            return notStarted("DALYTRAN staging " + row.get("job_instance_id") + " is claimed by POSTTRAN job instance "
                    + row.get("posttran_job_instance_id") + " (" + row.get("status") + ") and not posted: rerun or "
                    + "abandon it before cycle " + date);
        }
        List<Long> staged = jdbc.queryForList("select job_instance_id from batch.dalytran_staging "
                + "where posted_at is null and posttran_job_instance_id is null "
                + "order by loaded_at desc, job_instance_id desc limit 1", Long.class);
        String staging = staged.isEmpty() ? NightlyCycleJobConfiguration.NO_DALYTRAN : staged.get(0).toString();
        if (staged.isEmpty()) {
            log.warn("NIGHTLY cron: no DALYTRAN staging is left to post; cycle {} runs with {}={} (POSTTRAN skipped)",
                    date, NightlyCycleJobConfiguration.DALYTRAN_INSTANCE, staging);
        }
        Map<String, String> params = new LinkedHashMap<>(cycleParams);
        params.put(NightlyCycleJobConfiguration.CYCLE_DATE, date.toString());
        params.put(NightlyCycleJobConfiguration.DALYTRAN_INSTANCE, staging);
        Map<String, String> dds = new LinkedHashMap<>();
        NightlyCycleJobConfiguration.INPUT_DDS.forEach(dd -> dds.put(dd, inputs.resolve(INPUT_FILES.get(dd)).toString()));
        return runner.run(new BatchCommandLine(NightlyCycleJobConfiguration.JOB, null, params, dds, null));
    }

    private static BatchRunResult notStarted(String reason) {
        log.warn("NIGHTLY cron: cycle not started: {}", reason);
        return BatchRunResult.notRun(reason);
    }
}
