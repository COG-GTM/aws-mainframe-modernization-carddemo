package com.carddemo.batch.schedule;

import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.batch.framework.BatchJobRunner;
import com.carddemo.batch.framework.BatchRunResult;
import com.carddemo.batch.tranrept.TranReptJobConfiguration;
import com.carddemo.common.traceability.CobolSource;
import java.nio.file.Path;
import java.time.Clock;
import java.time.LocalDate;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.scheduling.annotation.Scheduled;
import org.springframework.stereotype.Component;

/**
 * The cron trigger of {@code NIGHTLY} ({@code carddemo.batch.schedule.nightly.cron}, off by default; the CLI trigger is
 * {@code --job=NIGHTLY}). It starts the cycle of today's date for the latest DALYTRAN staging not yet posted, named
 * explicitly as POSTTRAN's {@code DALYTRAN-INSTANCE}, TRANREPT's report window from the first of the month to that
 * date, and the cycle's input DDs from
 * {@code carddemo.batch.schedule.nightly.inputs} (cardxref.txt, custdata.txt, trantype.txt, trancatg.txt,
 * discgrp.txt). It never reruns a failed cycle: an operator does, and until then NIGHTLY refuses new cycles.
 */
@Component
@CobolSource(program = "CLOSEFIL", note = "CardDemo.ca7 SCHID 030 / CardDemo.controlm daily folder: the cycle's start")
public class NightlyCycleScheduler {

    static final Map<String, String> INPUT_FILES = Map.of("XREFFILE", "cardxref.txt", "CUSTFILE", "custdata.txt",
            "TRANTYPE", "trantype.txt", "TRANCATG", "trancatg.txt", "DISCGRP", "discgrp.txt");
    private static final Logger log = LoggerFactory.getLogger(NightlyCycleScheduler.class);

    private final BatchJobRunner runner;
    private final JdbcTemplate jdbc;
    private final Path inputs;
    private final Clock clock;

    public NightlyCycleScheduler(BatchJobRunner runner, JdbcTemplate jdbc,
            @Value("${carddemo.batch.schedule.nightly.inputs:${carddemo.batch.datasets-root}/inputs}") Path inputs) {
        this.runner = runner;
        this.jdbc = jdbc;
        this.inputs = inputs;
        this.clock = Clock.systemDefaultZone();
    }

    @Scheduled(cron = "${carddemo.batch.schedule.nightly.cron:-}")
    public void trigger() {
        BatchRunResult result = startCycle(LocalDate.now(clock));
        if (result != null) {
            log.info("NIGHTLY cron: RC={} {}", result.returnCode(),
                    result.notRunReason() == null ? "" : result.notRunReason());
        }
    }

    /** Starts the cycle of {@code date}; null when there is no DALYTRAN staging left to post. */
    public BatchRunResult startCycle(LocalDate date) {
        List<Long> staged = jdbc.queryForList("select job_instance_id from batch.dalytran_staging "
                + "where posted_at is null and posttran_job_instance_id is null "
                + "order by loaded_at desc, job_instance_id desc limit 1", Long.class);
        if (staged.isEmpty()) {
            log.warn("NIGHTLY cron: no DALYTRAN staging is left to post; cycle {} not started", date);
            return null;
        }
        Map<String, String> params = new LinkedHashMap<>();
        params.put(NightlyCycleJobConfiguration.CYCLE_DATE, date.toString());
        params.put(NightlyCycleJobConfiguration.DALYTRAN_INSTANCE, staged.get(0).toString());
        params.put(TranReptJobConfiguration.START_DATE, date.withDayOfMonth(1).toString());
        params.put(TranReptJobConfiguration.END_DATE, date.toString());
        Map<String, String> dds = new LinkedHashMap<>();
        NightlyCycleJobConfiguration.INPUT_DDS.forEach(dd -> dds.put(dd, inputs.resolve(INPUT_FILES.get(dd)).toString()));
        return runner.run(new BatchCommandLine(NightlyCycleJobConfiguration.JOB, null, params, dds, null));
    }
}
