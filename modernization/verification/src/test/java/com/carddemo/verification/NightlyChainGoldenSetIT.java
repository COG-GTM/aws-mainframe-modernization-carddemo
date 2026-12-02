package com.carddemo.verification;

import static org.assertj.core.api.Assertions.assertThat;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.time.LocalDate;
import java.time.format.DateTimeFormatter;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

/**
 * s6.1 multi-day full-chain golden set: the s4.7 NIGHTLY chain (CLOSEFIL, TRANBKP, DISCGRP, POSTTRAN, INTCALC,
 * COMBTRAN, CREASTMT, TRANREPT, WAITSTEP, OPENFIL) over consecutive business days, the unmodified COBOL under GnuCOBOL
 * against {@code batch-service.jar --job=NIGHTLY}, one explicit CLI run per day with its CYCLE-DATE and
 * DALYTRAN-INSTANCE. The GnuCOBOL KSDSs (ACCTDATA, TCATBALF, TRANSACT) and the Java tables carry their state from job
 * to job and from day to day, and every job's outputs and the state it hands on are compared per day with the s4.2
 * {@code data-loader --golden} check. 2024-02-29 is a leap day and February's month-end business day, so INTCALC and
 * CREASTMT run in that day's chain; 2024-03-01 is the first day of the next cycle.
 *
 * <p>Report: {@code target/golden/NIGHTLY-CHAIN.txt} (job x day table, each check, the reviewed allow-list); every
 * masked field must be a row of {@code golden/nightly/allow-list.tsv} and every row must be used.
 */
class NightlyChainGoldenSetIT {

    static final List<LocalDate> DAYS = List.of(LocalDate.parse("2024-02-27"), LocalDate.parse("2024-02-28"),
            LocalDate.parse("2024-02-29"), LocalDate.parse("2024-03-01"));
    /** MONTH-END-BUSINESS-DAY (MonthlyCycleCalendar's default): February 2024 ends on Thursday the 29th. */
    static final LocalDate MONTH_END = LocalDate.parse("2024-02-29");
    static final Path ROOT = GoldenSetIT.TARGET.resolve("NIGHTLY-CHAIN");
    static final Path REPORT = GoldenSetIT.TARGET.resolve("NIGHTLY-CHAIN.txt");
    static final Path SPECS = GoldenSetIT.GOLDEN.resolve("nightly");
    static final List<String> CHAIN = List.of("CLOSEFIL", "TRANBKP", "DISCGRP", "POSTTRAN", "INTCALC", "COMBTRAN",
            "CREASTMT", "TRANREPT", "WAITSTEP", "OPENFIL");
    /** NIGHTLY step names that are not the job's name (CardDemo.ca7 CLCIFIL/OPCIFIL run CLOSEFIL/OPENFIL). */
    static final Map<String, String> STEP = Map.of("CLOSEFIL", "CLCIFIL", "OPENFIL", "OPCIFIL");
    /** Jobs whose outputs are compared, each with a golden/nightly spec (a missing spec fails the test). */
    static final List<String> COMPARED = List.of("TRANBKP", "POSTTRAN", "INTCALC", "COMBTRAN", "CREASTMT",
            "TRANREPT");
    /** Steps that run an unmodified COBOL program: the Java step's RC must be the program's RETURN-CODE. */
    static final Set<String> PROGRAM_RC = Set.of("POSTTRAN", "INTCALC", "CREASTMT", "TRANREPT");
    private static final Pattern MASKED = Pattern.compile("^OK\\s+(\\S+).*masked \\(reviewed\\): \\{(.*)}$");

    @BeforeAll
    static void requireGnuCobol() {
        GoldenSetIT.requireGnuCobol();
    }

    @Test
    void theNightlyChainMatchesCobolOverConsecutiveBusinessDays() throws Exception {
        GoldenSetIT.deleteTree(ROOT);
        Files.deleteIfExists(REPORT);
        for (String spec : List.of("TRANBKP", "POSTTRAN", "POSTTRAN-MONTHLY", "INTCALC", "COMBTRAN", "CREASTMT",
                "TRANREPT", "END-OF-DAY", "allow-list")) {
            assertThat(SPECS.resolve(spec + ".tsv")).as("golden/nightly spec").isRegularFile();
        }
        Path base = GoldenSetIT.editedData(ROOT.resolve("app"), Map.of(), null);
        NightlyChainFixtures.EdgeCards edges = NightlyChainFixtures.edgeCards(base.resolve("ASCII"));
        base = GoldenSetIT.editedData(ROOT.resolve("base"), NightlyChainFixtures.baseEdits(edges), null);
        Path ascii = base.resolve("ASCII");
        List<String> samples = Files.readAllLines(GoldenSetIT.DATA.resolve("ASCII/dailytran.txt"),
                StandardCharsets.ISO_8859_1);
        Cobol cobol = new Cobol(ROOT.resolve("cobol"), ascii);
        Path orphanXref = NightlyChainFixtures.orphanXref(ascii, ROOT.resolve("cardxref.orphan.txt"));

        GoldenSetIT.dataLoader("--source=ASCII", "--replace", "--data-dir=" + base);
        GoldenSetIT.execute("transaction", "DELETE FROM transaction.transactions");
        Path work = Files.createDirectories(ROOT.resolve("work"));
        Map<String, String> env = GoldenSetIT.batchEnv(work);
        List<Process> started = new ArrayList<>();
        Map<String, Map<String, String>> table = new LinkedHashMap<>();
        StringBuilder checks = new StringBuilder();
        Map<String, Set<String>> masked = new TreeMap<>();
        boolean green = true;
        try {
            GoldenSetIT.startServices(List.of("account", "transaction"), ROOT, started, env);
            for (int d = 0; d < DAYS.size(); d++) {
                LocalDate date = DAYS.get(d);
                boolean monthly = date.equals(MONTH_END);
                Path dayData = GoldenSetIT.editedData(ROOT.resolve("days").resolve(date.toString()), Map.of(), null);
                Files.write(dayData.resolve("ASCII/dailytran.txt"),
                        NightlyChainFixtures.dalytran(samples, edges, d + 1, date), StandardCharsets.ISO_8859_1);
                Path reference = Files.createDirectories(ROOT.resolve("reference").resolve(date.toString()));
                Path java = Files.createDirectories(ROOT.resolve("java").resolve(date.toString()));

                Path xref = monthly ? ascii.resolve("cardxref.txt") : orphanXref;
                cobol.xref(xref);
                GoldenSetIT.execute("account", "UPDATE account.card_xref SET acct_id = "
                        + Long.parseLong(monthly ? edges.orphanAcct() : NightlyChainFixtures.NO_ACCOUNT)
                        + " WHERE card_num = '" + NightlyChainFixtures.ORPHAN_CARD + "'");
                Map<String, Integer> cobolRc = cobol.day(date, monthly, dayData.resolve("ASCII/dailytran.txt"),
                        reference);

                GoldenSetIT.dataLoader("--source=ASCII", "--dataset=DALYTRAN.PS", "--data-dir=" + dayData);
                long staging = GoldenSetIT.latestStaging();
                GnuCobol.Run run = nightly(env, work, ascii, xref, date, staging);
                Files.writeString(ROOT.resolve("java-" + date + ".log"), run.output(), StandardCharsets.UTF_8);
                assertThat(run.exitCode()).as("NIGHTLY " + date + ":\n" + GoldenSetIT.tail(run.output())).isIn(0, 4);
                Map<String, String> javaRc = javaOutputs(date, monthly, ascii, base, java);

                Map<String, String> row = new LinkedHashMap<>();
                for (String job : CHAIN) {
                    String spec = job.equals("POSTTRAN") && monthly ? "POSTTRAN-MONTHLY" : job;
                    String javaStep = javaRc.getOrDefault(STEP.getOrDefault(job, job), "?");
                    if (PROGRAM_RC.contains(job) && cobolRc.containsKey(job)) {
                        assertThat(javaStep).as(job + " return code on " + date)
                                .isEqualTo("RC%04d".formatted(cobolRc.get(job)));
                    }
                    String result;
                    if (!COMPARED.contains(job) || (!monthly && Set.of("INTCALC", "CREASTMT").contains(job))) {
                        result = "-";
                    } else {
                        String report = check(spec, reference.resolve(job), java.resolve(job));
                        checks.append("== ").append(date).append(' ').append(job).append('\n').append(report);
                        green &= report.contains("g-harness OK");
                        collectMasked(report, masked);
                        result = report.lines().filter(l -> l.startsWith("g-harness")).findFirst().orElse("?")
                                .replace("g-harness ", "");
                    }
                    row.put(job, "Java " + javaStep + " / COBOL "
                            + (cobolRc.containsKey(job) ? cobolRc.get(job) : "-") + " / " + result);
                }
                String report = check("END-OF-DAY", reference.resolve("END-OF-DAY"), java.resolve("END-OF-DAY"));
                checks.append("== ").append(date).append(" END-OF-DAY\n").append(report);
                green &= report.contains("g-harness OK");
                collectMasked(report, masked);
                row.put("END-OF-DAY", report.lines().filter(l -> l.startsWith("g-harness")).findFirst().orElse("?")
                        .replace("g-harness ", ""));
                table.put(date + (monthly ? " (leap day, month-end)" : ""), row);
            }
        } finally {
            GoldenSetIT.stopAll(started);
        }

        List<String[]> allowList = Files.readAllLines(SPECS.resolve("allow-list.tsv")).stream()
                .filter(l -> !l.isBlank() && !l.startsWith("#")).map(l -> l.split("\t")).toList();
        String report = report(table, checks, masked, allowList);
        Files.writeString(REPORT, report, StandardCharsets.UTF_8);
        System.out.println(report);
        assertThat(green).as("every job and day matches:\n" + report).isTrue();
        for (String[] entry : allowList) {
            assertThat(entry).as("allow-list row: dataset, field, decision, reviewed reason").hasSize(4);
            assertThat(entry[2]).as("decision of " + entry[0] + " " + entry[1]).isNotBlank();
            assertThat(entry[3]).as("reason of " + entry[0] + " " + entry[1]).isNotBlank();
        }
        Set<String> allowed = allowList.stream().map(e -> e[0] + " " + e[1]).collect(Collectors.toSet());
        Set<String> used = masked.entrySet().stream()
                .flatMap(e -> e.getValue().stream().map(f -> e.getKey() + " " + f)).collect(Collectors.toSet());
        assertThat(allowed).as("every masked field is a reviewed allow-list row, and no row is unused")
                .containsExactlyInAnyOrderElementsOf(used);
        assertThat(table.values().stream().filter(r -> r.get("INTCALC").contains("OK")).count())
                .as("INTCALC and CREASTMT compared on the month-end day").isOne();
        assertCoverage();
    }

    /**
     * The generated days hit every CBTRN02C reject reason (100 card not in XREF, 101 account not found, 102 over limit,
     * 103 expired, also over the limit), the leap-day account posts on 2024-02-29 and is rejected (103) the day after,
     * and CBACT04C read its own group, ZEROAPR and the DEFAULT rows ({@code 1200-A-GET-DEFAULT-INT-RATE}).
     */
    private static void assertCoverage() throws IOException {
        Set<String> reasons = new TreeSet<>();
        for (LocalDate date : DAYS) {
            String ymd = date.format(DateTimeFormatter.BASIC_ISO_DATE);
            byte[] rejs = Files.readAllBytes(ROOT.resolve("reference").resolve(date.toString())
                    .resolve("POSTTRAN/DALYREJS"));
            Map<String, String> rejected = new LinkedHashMap<>();
            for (int at = 0; at + 430 <= rejs.length; at += 430) {
                rejected.put(new String(rejs, at, 16, StandardCharsets.ISO_8859_1),
                        new String(rejs, at + 350, 4, StandardCharsets.ISO_8859_1));
            }
            reasons.addAll(rejected.values());
            Map<String, String> expected = new TreeMap<>();
            NightlyChainFixtures.PROBES.forEach((seq, reason) -> expected.put("D%s%07d".formatted(ymd, seq), reason));
            String orphan = "D%s%07d".formatted(ymd, NightlyChainFixtures.DAILY_SAMPLES + 2);
            String leap = "D%s%07d".formatted(ymd, NightlyChainFixtures.LEAP_PROBE);
            if (date.equals(MONTH_END)) {
                // clean CARDXREF: the card finds its own account again, whose sample expiration date has passed
                expected.put(orphan, "0103");
            }
            if (date.isAfter(LocalDate.parse(NightlyChainFixtures.LEAP_EXPIRY))) {
                expected.put(leap, "0103");
            } else {
                assertThat(rejected).as("leap-day account posts up to its expiration day " + date)
                        .doesNotContainKey(leap);
            }
            Map<String, String> probes = new TreeMap<>(rejected);
            probes.keySet().retainAll(expected.keySet());
            assertThat(probes).as("CBTRN02C 1500-VALIDATE-TRAN reason of each probe on " + date)
                    .isEqualTo(expected);
        }
        assertThat(reasons).as("CBTRN02C reject reasons").containsExactly("0100", "0101", "0102", "0103");
        String sysout = Files.readString(ROOT.resolve("reference").resolve(MONTH_END.toString())
                .resolve("INTCALC/INTCALC.sysout"), StandardCharsets.ISO_8859_1);
        assertThat(sysout).as("CBACT04C DEFAULT fallback").contains("TRY WITH DEFAULT GROUP CODE");
        Set<String> groups = Files.readAllLines(ROOT.resolve("base/data/ASCII/acctdata.txt"), StandardCharsets.ISO_8859_1)
                .stream().filter(r -> r.length() >= 122).map(r -> r.substring(112, 122).strip())
                .collect(Collectors.toCollection(TreeSet::new));
        assertThat(groups).as("ACCT-GROUP-ID: own group, zero rate, unknown and blank (DEFAULT)")
                .containsExactly("", "A000000000", "NOSUCHGRP", "ZEROAPR");
    }

    /** One business day: the cycle's CLI trigger (NightlyCycleScheduler's DDs, the day's clocks, no WAITSTEP wait). */
    private static GnuCobol.Run nightly(Map<String, String> env, Path work, Path ascii, Path xref, LocalDate date,
                                        long staging) throws Exception {
        List<String> command = new ArrayList<>(List.of(GoldenSetIT.JAVA, "-jar",
                GoldenSetIT.jar("batch-service").toString(), "--job=NIGHTLY", "--param=CYCLE-DATE=" + date,
                "--param=DALYTRAN-INSTANCE=" + staging, "--param=CURRENT-DATE=" + date + "T00:00:00",
                "--param=RUN-TIMESTAMP=" + date + "T00:00", "--param=WAIT=00000000"));
        command.add("--dd=XREFFILE=" + xref);
        Map.of("CUSTFILE", "custdata.txt", "TRANTYPE", "trantype.txt",
                "TRANCATG", "trancatg.txt", "DISCGRP", "discgrp.txt")
                .forEach((dd, file) -> command.add("--dd=" + dd + "=" + ascii.resolve(file)));
        return GnuCobol.exec(command, env, null, work);
    }

    /**
     * Copies this cycle's Java outputs where the specs expect them: the generations its jobs cataloged, the cycle
     * directory's unloads (the KSDS state each job handed on) and the tables after the day; returns each chain step's
     * exit code.
     */
    private static Map<String, String> javaOutputs(LocalDate date, boolean monthly, Path ascii, Path base, Path java)
            throws Exception {
        long cycle = GoldenSetIT.count("batch", "select max(job_instance_id) from batch.batch_job_instance "
                + "where job_name = 'NIGHTLY'");
        Map<String, String> rc = new LinkedHashMap<>();
        for (List<String> step : GoldenSetIT.rows("batch", "select s.step_name, s.exit_message from "
                + "batch.batch_step_execution s join batch.batch_job_execution e on e.job_execution_id = "
                + "s.job_execution_id where e.job_instance_id = " + cycle + " order by s.step_execution_id")) {
            rc.put(step.get(0), step.get(1));
        }
        Path dir = ROOT.resolve("work/datasets/NIGHTLY/I" + cycle);
        copy(generation("AWS.M2.CARDDEMO.TRANSACT.BKUP", "TRANBKP"), java.resolve("TRANBKP/BKUP"));
        copy(generation("AWS.M2.CARDDEMO.DALYREJS", "POSTTRAN"), java.resolve("POSTTRAN/DALYREJS"));
        if (monthly) {
            record(dir.resolve("ACCTDATA.INTCALC.txt"), java.resolve("POSTTRAN/ACCTDATA.txt"), 300);
            record(dir.resolve("TCATBALF.txt"), java.resolve("POSTTRAN/TCATBALF.txt"), 50);
            copy(generation("AWS.M2.CARDDEMO.SYSTRAN", "INTCALC"), java.resolve("INTCALC/SYSTRAN"));
            record(dir.resolve("ACCTDATA.CREASTMT.txt"), java.resolve("INTCALC/ACCTDATA.txt"), 300);
            copy(dir.resolve("STATEMNT.PS"), java.resolve("CREASTMT/STMTFILE"));
            copy(dir.resolve("STATEMNT.HTML"), java.resolve("CREASTMT/HTMLFILE"));
        }
        copy(generation("AWS.M2.CARDDEMO.TRANSACT.COMBINED", "COMBTRAN"), java.resolve("COMBTRAN/SORTOUT"));
        record(dir.resolve("TRANSACT.txt"), java.resolve("COMBTRAN/TRANSACT.txt"), 350);
        copy(generation("AWS.M2.CARDDEMO.TRANREPT", "TRANREPT"), java.resolve("TRANREPT/TRANREPT"));
        GoldenSetIT.dataLoader("--source=ASCII", "--data-dir=" + base, "--unload=" + java.resolve("END-OF-DAY"),
                "--unload-outputs");
        assertThat(java.resolve("END-OF-DAY/ASCII/acctdata.txt")).as("canonical unload of " + date).isRegularFile();
        return rc;
    }

    /** The newest cataloged generation of {@code base} written by a {@code job} instance. */
    private static Path generation(String base, String job) throws Exception {
        return Path.of(GoldenSetIT.scalar("batch", "select g.path from batch.dataset_generation g join "
                + "batch.batch_job_instance i on i.job_instance_id = g.job_instance_id where g.base = '" + base
                + "' and i.job_name = '" + job + "' and g.status = 'CATALOGED' order by g.id desc limit 1"));
    }

    /**
     * A cycle-directory KSDS unload in record terms: Java writes it LINE SEQUENTIAL with trailing spaces dropped, which a
     * LINE SEQUENTIAL READ pads back to the LRECL; the reference unloads full records.
     */
    private static void record(Path from, Path to, int lrecl) throws IOException {
        Files.createDirectories(to.getParent());
        List<String> records = Files.readAllLines(from, StandardCharsets.ISO_8859_1).stream()
                .map(r -> String.format("%-" + lrecl + "s", r)).toList();
        Files.write(to, records, StandardCharsets.ISO_8859_1);
    }

    private static void copy(Path from, Path to) throws IOException {
        Files.createDirectories(to.getParent());
        Files.copy(from, to, StandardCopyOption.REPLACE_EXISTING);
    }

    private static String check(String spec, Path reference, Path actual) throws Exception {
        GnuCobol.Run check = GnuCobol.exec(List.of(GoldenSetIT.JAVA, "-jar", GoldenSetIT.jar("data-loader").toString(),
                "--golden=" + SPECS.resolve(spec + ".tsv"), "--reference=" + reference, "--actual=" + actual),
                Map.of(), null, ROOT);
        return check.output().lines().filter(l -> !l.startsWith("NOTE: Picked up JDK_JAVA_OPTIONS"))
                .collect(Collectors.joining("\n", "", "\n"));
    }

    private static void collectMasked(String report, Map<String, Set<String>> masked) {
        for (String line : report.lines().toList()) {
            Matcher m = MASKED.matcher(line);
            if (m.find()) {
                for (String entry : m.group(2).split(",\\s*")) {
                    masked.computeIfAbsent(m.group(1), k -> new LinkedHashSet<>()).add(entry.split("=")[0]);
                }
            }
        }
    }

    private static String report(Map<String, Map<String, String>> table, StringBuilder checks,
                                 Map<String, Set<String>> masked, List<String[]> allowList) {
        StringBuilder out = new StringBuilder("NIGHTLY full-chain golden set (s6.1): ").append(DAYS.size())
                .append(" business days, cell = Java step RC / COBOL RC / g-harness\n");
        table.forEach((day, row) -> {
            out.append("\n").append(day).append('\n');
            row.forEach((job, cell) -> out.append(String.format("  %-10s %s%n", job, cell)));
        });
        out.append("\nReviewed allow-list (golden/nightly/allow-list.tsv): dataset, field, decision, reason\n");
        for (String[] e : allowList) {
            out.append("  ").append(String.join(" | ", e)).append('\n');
        }
        out.append("Masked in this run: ").append(masked).append("\n\n").append(checks);
        return out.toString();
    }

    /**
     * The GnuCOBOL side: one set of KSDSs carried over the days, each JCL step re-done as its job does it (TRANBKP's
     * REPRO and DELETE/DEFINE, COMBTRAN's SORT and REPRO through src/test/cobol/COMBTRAN.cbl, the CREASTMT and TRANREPT
     * SORT steps through ReportFixtures), the programs themselves unmodified (compile shims as in GoldenSetIT).
     */
    static final class Cobol {
        private final Path work;
        private final Path ascii;
        private final Path acct;
        private final Path tcatbal;
        private final Path transact;
        private final Path xref;
        private final Path xrefByAcct;
        private final Path discgrp;
        private final Path cust;
        private final Path trantype;
        private final Path trancatg;
        private final Path posttran;
        private final Path combtran;
        private final Path creastmt;
        private final Path tranrept;
        private int load;

        Cobol(Path work, Path ascii) throws Exception {
            this.work = Files.createDirectories(work);
            this.ascii = ascii;
            acct = ksds("ACCTDATA", ascii.resolve("acctdata.txt"), 300, 11);
            tcatbal = ksds("TCATBALF", ascii.resolve("tcatbal.txt"), 50, 17);
            transact = ksds("TRANSACT", Files.createFile(work.resolve("TRANSACT.empty")), 350, 16);
            xref = work.resolve("CARDXREF.ksds");
            xrefByAcct = work.resolve("CARDXREF.AIX.ksds");
            discgrp = ksds("DISCGRP", ascii.resolve("discgrp.txt"), 50, 16);
            cust = ksds("CUSTDATA", ascii.resolve("custdata.txt"), 500, 9);
            trantype = ksds("TRANTYPE", ascii.resolve("trantype.txt"), 60, 2);
            trancatg = ksds("TRANCATG", ascii.resolve("trancatg.txt"), 60, 6);
            posttran = compile("POSTTRAN", GoldenSetIT.POSTTRAN);
            combtran = GnuCobol.compile(Files.createDirectories(work.resolve("COMBTRAN")), "COMBTRAN",
                    List.of(GnuCobol.SHIMS.resolve("COMBTRAN.cbl")));
            creastmt = compile("CREASTMT", GoldenSetIT.CREASTMT);
            tranrept = compile("TRANREPT", GoldenSetIT.TRANREPT);
        }

        /** The day's CARDXREF, by card and through its AIX by XREF-ACCT-ID (XREFFILE.jcl DEFINE AIX + BLDINDEX). */
        void xref(Path cardxref) throws Exception {
            Files.deleteIfExists(xref);
            Files.deleteIfExists(xrefByAcct);
            GnuCobol.loadKsds(work, "CARDXREF", cardxref, xref, 50, 0, 16);
            GnuCobol.loadKsds(work, "CARDXAIX", cardxref, xrefByAcct, 50, 0, 16, 25, 11);
        }

        private Path compile(String name, GoldenSetIT.GoldenJob job) throws Exception {
            Path dir = Files.createDirectories(work.resolve(name));
            List<Path> sources = new ArrayList<>();
            for (Path source : GoldenSetIT.patched(dir, job)) {
                sources.add(GnuCobol.patched(dir.resolve("shimmed"), source));
            }
            return GnuCobol.compile(dir, job.job(), sources, job.extras().includes());
        }

        private Path ksds(String name, Path source, int lrecl, int keyLength) throws Exception {
            Path file = work.resolve(name + ".ksds");
            Files.deleteIfExists(file);
            GnuCobol.loadKsds(work, name, source, file, lrecl, 0, keyLength);
            return file;
        }

        /** Runs the chain for {@code date}; outputs go to {@code reference/<JOB>/}; returns each step's RC. */
        Map<String, Integer> day(LocalDate date, boolean monthly, Path dalytran, Path reference) throws Exception {
            String clock = date.toString().replace('-', '/') + " 00:00:00.00";
            Map<String, Integer> rc = new LinkedHashMap<>();
            Path bkup = tranbkp(reference.resolve("TRANBKP"));
            rc.put("POSTTRAN", posttran(dalytran, reference.resolve("POSTTRAN"), clock, monthly));
            Path systran = null;
            if (monthly) {
                systran = reference.resolve("INTCALC/SYSTRAN");
                rc.put("INTCALC", intcalc(date, systran, clock));
            }
            rc.put("COMBTRAN", combtran(bkup, systran, reference.resolve("COMBTRAN"), clock));
            List<String> transactLines = Files.readAllLines(reference.resolve("COMBTRAN/TRANSACT.txt"),
                    StandardCharsets.ISO_8859_1);
            if (monthly) {
                rc.put("CREASTMT", creastmt(transactLines, reference.resolve("CREASTMT"), clock));
            }
            rc.put("TRANREPT", tranrept(transactLines, date, reference.resolve("TRANREPT"), clock));
            Path eod = Files.createDirectories(reference.resolve("END-OF-DAY/ASCII"));
            unload(acct, "acctdata.txt", 300, 11, eod.resolve("acctdata.txt"));
            unload(tcatbal, "tcatbal.txt", 50, 17, eod.resolve("tcatbal.txt"));
            unload(transact, null, 350, 16, eod.resolve("transact.txt"));
            return rc;
        }

        /** TRANBKP STEP05R REPROC TRANSACT -> TRANSACT.BKUP(+1), STEP05 DELETE/DEFINE of the KSDS (empty). */
        private Path tranbkp(Path out) throws Exception {
            Path bkup = out.resolve("BKUP");
            Files.createDirectories(out);
            GnuCobol.unloadKsds(work, "TRANBKUP", transact, bkup, 350, 0, 16, true);
            Files.delete(transact);
            GnuCobol.loadKsds(work, "TRANSACT", work.resolve("TRANSACT.empty"), transact, 350, 0, 16);
            return bkup;
        }

        /** POSTTRAN STEP15 CBTRN02C; on the monthly day the KSDSs it hands INTCALC are unloaded as well. */
        private int posttran(Path dalytran, Path out, String clock, boolean monthly) throws Exception {
            Files.createDirectories(out);
            Path fixed = GoldenSetIT.fixedLength(dalytran, out.resolve("DALYTRAN.fb"), 350);
            Map<String, Path> dds = new LinkedHashMap<>();
            dds.put("DALYTRAN", fixed);
            dds.put("DALYREJS", out.resolve("DALYREJS"));
            dds.put("TRANFILE", transact);
            dds.put("XREFFILE", xref);
            dds.put("ACCTFILE", acct);
            dds.put("TCATBALF", tcatbal);
            int rc = run("POSTTRAN", posttran, dds, clock, out);
            assertThat(rc).as("CBTRN02C rejects some of the day's records").isEqualTo(4);
            if (monthly) {
                unload(acct, "acctdata.txt", 300, 11, out.resolve("ACCTDATA.txt"));
                unload(tcatbal, "tcatbal.txt", 50, 17, out.resolve("TCATBALF.txt"));
            }
            return rc;
        }

        /** INTCALC STEP15 CBACT04C with {@code PARM='yyyymmdd00'} of the cycle date (src/test/cobol/INTCALC.cbl). */
        private int intcalc(LocalDate date, Path systran, String clock) throws Exception {
            Path dir = Files.createDirectories(work.resolve("INTCALC-" + date));
            String parm = date.format(DateTimeFormatter.BASIC_ISO_DATE) + "00";
            Path wrapper = dir.resolve("INTCALC.cbl");
            Files.writeString(wrapper, Files.readString(GnuCobol.SHIMS.resolve("INTCALC.cbl"),
                    StandardCharsets.ISO_8859_1).replace("'2022071800'", "'" + parm + "'"), StandardCharsets.ISO_8859_1);
            List<Path> sources = new ArrayList<>(List.of(wrapper));
            for (Path source : GoldenSetIT.INTCALC.sources().subList(1, GoldenSetIT.INTCALC.sources().size())) {
                sources.add(GnuCobol.patched(dir.resolve("shimmed"), source));
            }
            Path exe = GnuCobol.compile(dir, "INTCALC", sources);
            Files.createDirectories(systran.getParent());
            Map<String, Path> dds = new LinkedHashMap<>();
            dds.put("TCATBALF", tcatbal);
            dds.put("XREFFILE", xrefByAcct);
            dds.put("ACCTFILE", acct);
            dds.put("DISCGRP", discgrp);
            dds.put("TRANSACT", systran);
            int rc = run("INTCALC", exe, dds, clock, systran.getParent());
            assertThat(rc).as("CBACT04C RC").isZero();
            unload(acct, "acctdata.txt", 300, 11, systran.resolveSibling("ACCTDATA.txt"));
            return rc;
        }

        /** COMBTRAN STEP05R SORT BKUP(0) + SYSTRAN(0) (DUMMY off the monthly day), STEP10 REPRO into TRANSACT. */
        private int combtran(Path bkup, Path systran, Path out, String clock) throws Exception {
            Files.createDirectories(out);
            Map<String, Path> dds = new LinkedHashMap<>();
            dds.put("SORTIN", fixedKsds("BKUP", bkup));
            dds.put("SORTIN2", fixedKsds("SYSTRAN", systran != null ? systran
                    : Files.write(out.resolve("SYSTRAN.dummy"), new byte[0])));
            dds.put("SORTOUT", out.resolve("SORTOUT"));
            dds.put("TRANFILE", transact);
            int rc = run("COMBTRAN", combtran, dds, clock, out);
            assertThat(rc).as("COMBTRAN REPRO").isZero();
            unload(transact, null, 350, 16, out.resolve("TRANSACT.txt"));
            return rc;
        }

        /** CREASTMT STEP010 SORT + STEP020 REPRO (TRXFL KSDS), STEP040 CBSTM03A/CBSTM03B. */
        private int creastmt(List<String> transactLines, Path out, String clock) throws Exception {
            Files.createDirectories(out);
            Path sorted = Files.write(out.resolve("TRXFL.SEQ"), ReportFixtures.creastmtSort(transactLines));
            Path trxfl = work.resolve("TRXFL.ksds");
            Files.deleteIfExists(trxfl);
            GnuCobol.loadKsds(work, "TRXFL", sorted, trxfl, 350, 0, 32);
            Map<String, Path> dds = new LinkedHashMap<>();
            dds.put("TRNXFILE", trxfl);
            dds.put("XREFFILE", xref);
            dds.put("CUSTFILE", cust);
            dds.put("ACCTFILE", acct);
            dds.put("STMTFILE", out.resolve("STMTFILE"));
            dds.put("HTMLFILE", out.resolve("HTMLFILE"));
            int rc = run("CREASTMT", creastmt, dds, clock, out);
            assertThat(rc).as("CBSTM03A RC").isZero();
            return rc;
        }

        /** TRANREPT STEP05R REPRO + SORT INCLUDE month to date, STEP10R CBTRN03C with DATEPARM. */
        private int tranrept(List<String> transactLines, LocalDate date, Path out, String clock) throws Exception {
            Files.createDirectories(out);
            String start = date.withDayOfMonth(1).toString();
            Map<String, Path> dds = new LinkedHashMap<>();
            dds.put("TRANFILE", Files.write(out.resolve("TRANFILE"),
                    ReportFixtures.tranreptSort(transactLines, start, date.toString())));
            dds.put("CARDXREF", xref);
            dds.put("TRANTYPE", trantype);
            dds.put("TRANCATG", trancatg);
            dds.put("DATEPARM", Files.write(out.resolve("DATEPARM"), ReportFixtures.dateParm(start, date.toString())));
            dds.put("TRANREPT", out.resolve("TRANREPT"));
            int rc = run("TRANREPT", tranrept, dds, clock, out);
            assertThat(rc).as("CBTRN03C RC").isZero();
            return rc;
        }

        private Path fixedKsds(String name, Path fixed) throws Exception {
            Path file = work.resolve(name + ".in.ksds");
            Files.deleteIfExists(file);
            GnuCobol.loadKsds(work, name, fixed, file, 350, 0, 16, true);
            return file;
        }

        private void unload(Path ksds, String sample, int lrecl, int keyLength, Path target) throws Exception {
            GnuCobol.unloadKsds(work, "U" + (++load), ksds, target, lrecl, 0, keyLength);
            if (sample != null) {
                GoldenSetIT.keepLineFraming(target, ascii.resolve(sample), lrecl);
            }
        }

        private int run(String job, Path exe, Map<String, Path> dds, String clock, Path out) throws Exception {
            GnuCobol.Run run = GnuCobol.run(exe, dds, null, clock);
            Files.writeString(out.resolve(job + ".sysout"), run.output(), StandardCharsets.ISO_8859_1);
            return run.exitCode();
        }
    }
}
