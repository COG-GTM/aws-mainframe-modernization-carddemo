package com.carddemo.verification;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.common.testsupport.CarddemoPaths;
import com.carddemo.common.testsupport.CarddemoPostgres;
import com.carddemo.common.testsupport.ServiceTokenFixture;
import java.io.IOException;
import java.net.ServerSocket;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.function.IntFunction;
import java.util.function.UnaryOperator;
import java.util.stream.Collectors;
import org.flywaydb.core.Flyway;
import org.junit.jupiter.api.Assumptions;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

/**
 * g-harness (s4.2, ADR-0013): each batch program runs under GnuCOBOL and as its Java job on the same input, then
 * {@code data-loader --golden} compares every output dataset byte for byte and field by field. The Java side runs as
 * shipped: the s3.3 load ({@code data-loader --replace}), the s3.4 unload as the job's KSDS input, {@code java -jar
 * batch-service.jar --job=...}, and the s3.4 unload of the KSDS state afterwards (TRANSACT through
 * {@code --unload-outputs}). Reports go to {@code target/golden/<JOB>.txt}.
 *
 * <p>Without {@code cobc} on the PATH the harness is skipped, unless {@code -Dgolden.required=true} (or
 * {@code GOLDEN_REQUIRED=true}), as in the CI job {@code golden-set}, where a missing compiler fails it.
 */
class GoldenSetIT {

    static final Path DATA = CarddemoPaths.find("app/data");
    static final Path GOLDEN = CarddemoPaths.find("modernization/verification/src/test/resources/golden");
    static final Path TARGET = CarddemoPaths.find("modernization/verification").resolve("target/golden");
    static final String JAVA = ProcessHandle.current().info().command().orElse("java");

    /** A KSDS: its line-sequential source under app/data/ASCII (null: empty), LRECL and key position. */
    record Ksds(String dd, String name, String asciiFile, int lrecl, int keyOffset, int keyLength, int altOffset,
                int altLength) {

        Ksds(String dd, String name, String asciiFile, int lrecl, int keyOffset, int keyLength) {
            this(dd, name, asciiFile, lrecl, keyOffset, keyLength, -1, 0);
        }
    }

    /** Builds the job's input data in a copy of app/data/ASCII before line edits apply (e.g. a GnuCOBOL pre-step). */
    @FunctionalInterface
    interface DataStep {
        void prepare(Path ascii, Path work) throws Exception;
    }

    /**
     * One batch program of the golden set: COBOL sources (main program first, then shims), the KSDS it reads or
     * updates, its sequential output DDs, and the Java job's extra arguments; optionally a {@link DataStep} that builds
     * the input data and the domain services the Java job calls (started from their jars for the run).
     */
    record GoldenJob(String name, String job, List<Path> sources, List<Ksds> ksds, List<String> outputs,
                     List<String> javaArgs, Map<String, UnaryOperator<String>> edits, DataStep prepare,
                     List<String> services, Extras extras) {

        GoldenJob(String job, List<Path> sources, List<Ksds> ksds, List<String> outputs, List<String> javaArgs) {
            this(job, job, sources, ksds, outputs, javaArgs, Map.of(), null, List.of(), Extras.NONE);
        }

        GoldenJob(String name, String job, List<Path> sources, List<Ksds> ksds, List<String> outputs,
                  List<String> javaArgs, Map<String, UnaryOperator<String>> edits, Extras extras) {
            this(name, job, sources, ksds, outputs, javaArgs, edits, null, List.of(), extras);
        }

        /** The same job on app/data/ASCII with each named file's lines edited (both sides read the edited copy). */
        GoldenJob variant(String suffix, Map<String, UnaryOperator<String>> lineEdits) {
            return new GoldenJob(job + "-" + suffix, job, sources, ksds, outputs, javaArgs, lineEdits, prepare,
                    services, extras);
        }

        GoldenJob withData(DataStep step, List<String> domainServices) {
            return new GoldenJob(name, job, sources, ksds, outputs, javaArgs, edits, step, domainServices, extras);
        }
    }

    /**
     * Generated input DDs (s4.5): bound for the GnuCOBOL reference, the Java job or both. With a key length the
     * reference side is a GnuCOBOL indexed file loaded from the line-sequential content.
     */
    record Fixture(String dd, boolean reference, boolean java, FixtureContent content, int lrecl, int keyLength) {
    }

    @FunctionalInterface
    interface FixtureContent {
        byte[] build(Path data) throws IOException;
    }

    /**
     * A reference-only compile shim applied to a copy of an unmodified source: lines {@code first..last} (1-based)
     * become comments, and the build fails unless they still begin and end with the recorded text.
     */
    record SourcePatch(String source, int first, int last, String firstText, String lastText, String reason) {
    }

    /** Copybook shim directories, source patches and fixtures of a job (s4.5). */
    record Extras(List<Path> includes, List<SourcePatch> patches, List<Fixture> fixtures) {
        static final Extras NONE = new Extras(List.of(), List.of(), List.of());
    }

    static final List<Ksds> STATE = List.of(
            new Ksds("ACCTFILE", "ACCTDATA", "acctdata.txt", 300, 0, 11),
            new Ksds("TRANFILE", "TRANSACT", null, 350, 0, 16));

    static final GoldenJob READACCT = new GoldenJob("READACCT",
            List.of(GnuCobol.REPO.resolve("app/cbl/CBACT01C.cbl"), GnuCobol.SHIMS.resolve("COBDATFT.cbl"),
                    GnuCobol.SHIMS.resolve("CEE3ABD.c")),
            STATE, List.of("OUTFILE", "ARRYFILE", "VBRCFILE"), List.of());

    /**
     * The sample accounts all have a zero cycle debit, so 1300-POPUL-ACCT-RECORD always takes its MOVE. This variant
     * gives every third account a nonzero ACCT-CURR-CYC-DEBIT (+125.00 or -0.99) to cover the path that keeps the
     * previous record's OUT-ACCT-CURR-CYC-DEBIT.
     */
    static final GoldenJob READACCT_DEBIT = READACCT.variant("DEBIT", Map.of("acctdata.txt", new UnaryOperator<>() {
        private int line;

        @Override
        public String apply(String record) {
            int n = line++;
            String debit = n % 6 == 0 ? "00000001250{" : n % 6 == 3 ? "00000000099R" : null;
            return debit == null ? record : record.substring(0, 90) + debit + record.substring(102);
        }
    }));

    /**
     * INTCALC (CBACT04C) after POSTTRAN, as the ticket's acceptance and the goldenChain order it (POSTTRAN, TRANBKP,
     * INTCALC): {@link #postTran} runs CBTRN02C under GnuCOBOL on the sample DALYTRAN, and its ACCTDATA and TCATBALF
     * become both sides' input (the samples' category balances are all zero). XREFFILE is read by its alternate key
     * XREF-ACCT-ID. Account rewrites go through account-service (ADR-0004); interest rows go to TRANSACT (SYSTRAN).
     * The sample accounts have a blank ACCT-GROUP-ID, so every rate comes from the DEFAULT group, and the type 03 rows
     * POSTTRAN adds have a zero DEFAULT rate (no transaction).
     */
    static final GoldenJob INTCALC = new GoldenJob("INTCALC",
            List.of(GnuCobol.SHIMS.resolve("INTCALC.cbl"), GnuCobol.REPO.resolve("app/cbl/CBACT04C.cbl"),
                    GnuCobol.SHIMS.resolve("CEE3ABD.c")),
            List.of(new Ksds("TCATBALF", "TCATBALF", "tcatbal.txt", 50, 0, 17),
                    new Ksds("XREFFILE", "CARDXREF", "cardxref.txt", 50, 0, 16, 25, 11),
                    new Ksds("ACCTFILE", "ACCTDATA", "acctdata.txt", 300, 0, 11),
                    new Ksds("DISCGRP", "DISCGRP", "discgrp.txt", 50, 0, 16)),
            List.of("TRANSACT"), List.of("--parm=2022071800", "--param=RUN-TIMESTAMP=2022-07-18T00:00"))
            .withData(GoldenSetIT::postTran, List.of("account"));

    /**
     * Own-group and zero-rate cases: every third account gets ACCT-GROUP-ID A000000000 (its own DISCGRP rows), the
     * next ZEROAPR (rate 0: no transaction, yet the account is still rewritten with its cycle totals reset), the rest
     * stay blank (DEFAULT).
     */
    static final GoldenJob INTCALC_GROUPS = INTCALC.variant("GROUPS", Map.of("acctdata.txt", new UnaryOperator<>() {
        private int line;

        @Override
        public String apply(String record) {
            int n = line++;
            String group = n % 3 == 0 ? "A000000000" : n % 3 == 1 ? "ZEROAPR   " : null;
            return group == null ? record : record.substring(0, 112) + group + record.substring(122);
        }
    }));

    /** Zero-balance case: every other category balance is zero, so its transaction carries a zero amount. */
    static final GoldenJob INTCALC_ZEROBAL = INTCALC.variant("ZEROBAL", Map.of("tcatbal.txt", new UnaryOperator<>() {
        private int line;

        @Override
        public String apply(String record) {
            return line++ % 2 == 0 ? record.substring(0, 17) + "0000000000{" + record.substring(28) : record;
        }
    }));

    /**
     * Read-only KSDS lookups (opened INPUT) as fixtures rather than {@link Ksds}: the sample file is the Java job's DD
     * and the reference's indexed file, the Java job must leave it unchanged, and no unload is compared (GnuCOBOL's
     * unload pads the short sample lines to LRECL, so it would only compare the harness with itself).
     */
    static Fixture lookup(String dd, String asciiFile, int lrecl, int keyLength) {
        return new Fixture(dd, true, true, data -> Files.readAllBytes(data.resolve("ASCII").resolve(asciiFile)), lrecl,
                keyLength);
    }

    /**
     * s4.5 TRANREPT (STEP05R SORT, CBTRN03C): TRANSACT from dailytran.txt, every tenth record posted on the frozen
     * 2022-07-18, so the JCL window 2022-01-01..2022-07-06 (SORT INCLUDE and DATEPARM alike) drops it.
     */
    static GoldenJob tranrept(String name, IntFunction<String> procDate, String parmStart, String parmEnd) {
        String start = "2022-01-01";
        String end = "2022-07-06";
        return new GoldenJob(name, "TRANREPT",
                List.of(GnuCobol.REPO.resolve("app/cbl/CBTRN03C.cbl"), GnuCobol.SHIMS.resolve("CEE3ABD.c")),
                List.of(), List.of("TRANREPT"), List.of(), Map.of(), new Extras(List.of(), List.of(), List.of(
                        lookup("CARDXREF", "cardxref.txt", 50, 16),
                        lookup("TRANTYPE", "trantype.txt", 60, 2),
                        lookup("TRANCATG", "trancatg.txt", 60, 6),
                        new Fixture("TRANSACT", false, true,
                                data -> ReportFixtures.lineSequential(ReportFixtures.transact(data, procDate)), 350, 0),
                        new Fixture("TRANFILE", true, false, data -> ReportFixtures.tranreptSort(
                                ReportFixtures.transact(data, procDate), start, end), 350, 0),
                        new Fixture("DATEPARM", true, true, data -> ReportFixtures.dateParm(parmStart, parmEnd), 80,
                                0))));
    }

    static final GoldenJob TRANREPT = tranrept("TRANREPT", ReportFixtures::postedDate, "2022-01-01", "2022-07-06");

    /**
     * DATEPARM narrower than the SORT window: the first card-ordered record outside it hits CBTRN03C's
     * {@code NEXT SENTENCE}, which leaves the read loop, so the report stops there without page or grand totals.
     */
    static final GoldenJob TRANREPT_DATEPARM = tranrept("TRANREPT-DATEPARM", ReportFixtures::spreadDate,
            "2022-06-01", "2022-06-20");

    /**
     * s4.5 CREASTMT (STEP010 SORT, STEP020 REPRO, CBSTM03A + CBSTM03B): the reference reads TRXFL.VSAM.KSDS built by
     * re-doing STEP010/STEP020 from the same TRANSACT. Reference-only shims: CUSTREC.cpy with its tab indentation
     * expanded (src/test/cobol/cpy), and the z/OS TIOT walk of the first paragraph commented out (it only DISPLAYs
     * DD names through PSA/TCB/TIOT control blocks, which do not exist under GnuCOBOL).
     */
    static final GoldenJob CREASTMT = new GoldenJob("CREASTMT", "CREASTMT",
            List.of(GnuCobol.REPO.resolve("app/cbl/CBSTM03A.CBL"), GnuCobol.REPO.resolve("app/cbl/CBSTM03B.CBL"),
                    GnuCobol.SHIMS.resolve("CEE3ABD.c")),
            List.of(), List.of("STMTFILE", "HTMLFILE"), List.of(), Map.of(),
            new Extras(List.of(GnuCobol.SHIMS.resolve("cpy")),
                    List.of(new SourcePatch("app/cbl/CBSTM03A.CBL", 266, 291, "SET ADDRESS OF PSA-BLOCK", "END-IF.",
                            "TIOT walk (z/OS control blocks)")),
                    List.of(lookup("XREFFILE", "cardxref.txt", 50, 16),
                            lookup("CUSTFILE", "custdata.txt", 500, 9),
                            lookup("ACCTFILE", "acctdata.txt", 300, 11),
                            new Fixture("TRANSACT", false, true, data -> ReportFixtures.lineSequential(
                                    ReportFixtures.transact(data, ReportFixtures::postedDate)), 350, 0),
                            new Fixture("TRNXFILE", true, false, data -> ReportFixtures.creastmtSort(
                                    ReportFixtures.transact(data, ReportFixtures::postedDate)), 350, 32))));

    /**
     * s4.5 PRTCATBL (STEP05R REPRO, STEP10R SORT/OUTREC): STEP10R is DFSORT only, so the reference is
     * src/test/cobol/PRTCATBL.cbl, a COBOL SORT re-doing the JCL's SORT FIELDS and OUTREC (41 bytes into LRECL 40).
     */
    static final GoldenJob PRTCATBL = new GoldenJob("PRTCATBL", "PRTCATBL",
            List.of(GnuCobol.SHIMS.resolve("PRTCATBL.cbl")), List.of(), List.of("SORTOUT"), List.of(), Map.of(),
            new Extras(List.of(), List.of(), List.of(
                    new Fixture("TCATBALF", false, true, ReportFixtures::tcatbal, 50, 0),
                    new Fixture("SORTIN", true, false, ReportFixtures::tcatbal, 50, 0))));

    static final Map<String, String> ENV = new HashMap<>();

    @BeforeAll
    static void requireGnuCobol() {
        boolean required = Boolean.getBoolean("golden.required")
                || "true".equalsIgnoreCase(System.getenv("GOLDEN_REQUIRED"));
        if (required) {
            assertThat(GnuCobol.available()).as("cobc (GnuCOBOL 3.1) on the PATH: golden.required is set").isTrue();
        } else {
            Assumptions.assumeTrue(GnuCobol.available(), "cobc not on the PATH: golden-set harness skipped");
        }
        String url = CarddemoPostgres.container().getJdbcUrl();
        ENV.put("CARDDEMO_DB_URL", url);
        for (String service : CarddemoPostgres.SERVICES) {
            // set both, so a host's own *_DB_USER cannot point the loader at a role the test database lacks
            ENV.put(service.toUpperCase(Locale.ROOT) + "_DB_USER", CarddemoPostgres.username(service));
            ENV.put(service.toUpperCase(Locale.ROOT) + "_DB_PASSWORD", CarddemoPostgres.password(service));
            Path migrations = CarddemoPaths.find("modernization/" + service + "-service/src/main/resources/db/migration");
            Flyway.configure()
                    .dataSource(url, CarddemoPostgres.username(service), CarddemoPostgres.password(service))
                    .schemas(service).defaultSchema(service).createSchemas(false)
                    .locations("filesystem:" + migrations)
                    .load().migrate();
        }
    }

    @Test
    void readacctMatchesCbact01cUnderGnuCobol() throws Exception {
        String report = goldenSet(READACCT);

        assertThat(report).contains("g-harness OK: 5 datasets").doesNotContain("MISMATCH");
    }

    @Test
    void readacctMatchesCbact01cWithNonzeroCycleDebits() throws Exception {
        String report = goldenSet(READACCT_DEBIT);

        assertThat(report).contains("g-harness OK: 5 datasets").doesNotContain("MISMATCH");
    }

    @Test
    void tranreptMatchesCbtrn03cUnderGnuCobol() throws Exception {
        String report = goldenSet(TRANREPT);

        assertThat(report).contains("g-harness OK: 1 dataset").doesNotContain("MISMATCH");
    }

    @Test
    void tranreptStopsLikeCbtrn03cOnADateOutsideDateparm() throws Exception {
        String report = goldenSet(TRANREPT_DATEPARM);

        assertThat(report).contains("g-harness OK: 1 dataset").doesNotContain("MISMATCH");
    }

    @Test
    void creastmtMatchesCbstm03aUnderGnuCobol() throws Exception {
        String report = goldenSet(CREASTMT);

        assertThat(report).contains("g-harness OK: 2 datasets").doesNotContain("MISMATCH");
    }

    @Test
    void intcalcMatchesCbact04cAfterPosttran() throws Exception {
        String report = goldenSet(INTCALC);

        assertThat(report).contains("g-harness OK: 5 datasets").doesNotContain("MISMATCH");
        assertThat(TARGET.resolve("INTCALC/reference/TRANSACT")).as("POSTTRAN balances earn interest").isNotEmptyFile();
    }

    @Test
    void intcalcMatchesCbact04cWithOwnAndZeroRateGroups() throws Exception {
        String report = goldenSet(INTCALC_GROUPS);

        assertThat(report).contains("g-harness OK: 5 datasets").doesNotContain("MISMATCH");
    }

    @Test
    void intcalcMatchesCbact04cWithZeroBalances() throws Exception {
        String report = goldenSet(INTCALC_ZEROBAL);

        assertThat(report).contains("g-harness OK: 5 datasets").doesNotContain("MISMATCH");
    }

    @Test
    void prtcatblMatchesTheJclSortUnderGnuCobol() throws Exception {
        String report = goldenSet(PRTCATBL);

        assertThat(report).contains("g-harness OK: 1 dataset").doesNotContain("MISMATCH");
    }

    /** COBSWAIT's CALL 'MVSWAIT' runs through the C shim: SYSIN 00000020 waits 20 hundredths of a second. */
    @Test
    void cobswaitWaitsThroughTheMvswaitShim() throws Exception {
        Path work = Files.createDirectories(TARGET.resolve("WAITSTEP"));
        Path exe = GnuCobol.compile(work, "COBSWAIT", List.of(GnuCobol.REPO.resolve("app/cbl/COBSWAIT.cbl"),
                GnuCobol.SHIMS.resolve("MVSWAIT.c")));
        long start = System.nanoTime();
        GnuCobol.Run run = GnuCobol.run(exe, Map.of(), "00000020\n");

        assertThat(run.exitCode()).as(run.output()).isZero();
        assertThat((System.nanoTime() - start) / 1_000_000).isGreaterThanOrEqualTo(200);
    }

    /** Runs both sides and the comparison; returns the report and fails the test on any unexplained difference. */
    static String goldenSet(GoldenJob job) throws Exception {
        Path spec = GOLDEN.resolve(job.job() + ".tsv");
        List<String> specFiles = Files.readAllLines(spec).stream().filter(l -> !l.isBlank() && !l.startsWith("#"))
                .map(l -> l.split("\t")[1]).toList();
        assertThat(specFiles).as("every output DD and KSDS of " + job.job() + " is compared").containsAll(job.outputs())
                .containsAll(job.ksds().stream().map(k -> "ASCII/" + asciiName(k)).toList());
        Path root = TARGET.resolve(job.name());
        deleteTree(root);
        Path data = job.edits().isEmpty() && job.prepare() == null ? DATA
                : editedData(root.resolve("app"), job.edits(), job.prepare());
        Path work = Files.createDirectories(root.resolve("work"));
        Path reference = Files.createDirectories(root.resolve("reference"));
        Path javaOut = Files.createDirectories(root.resolve("java"));

        // GnuCOBOL reference: KSDS loaded from app/data/ASCII, program run, KSDS state unloaded
        Path exe = GnuCobol.compile(work, job.job(), patched(work, job), job.extras().includes());
        Map<String, Path> dds = new LinkedHashMap<>();
        for (Ksds k : job.ksds()) {
            Path source = k.asciiFile() == null ? Files.createFile(work.resolve(k.name() + ".empty"))
                    : data.resolve("ASCII").resolve(k.asciiFile());
            Path ksds = work.resolve(k.name() + ".ksds");
            GnuCobol.loadKsds(work, k.name(), source, ksds, k.lrecl(), k.keyOffset(), k.keyLength(), k.altOffset(),
                    k.altLength());
            dds.put(k.dd(), ksds);
        }
        Path fixtures = Files.createDirectories(root.resolve("fixtures"));
        Map<String, Path> javaFixtures = new LinkedHashMap<>();
        for (Fixture f : job.extras().fixtures()) {
            Path file = Files.write(fixtures.resolve(f.dd() + (!f.reference() ? ".java" : f.java() ? ".both" : ".reference")),
                    f.content().build(data));
            if (f.java()) {
                javaFixtures.put(f.dd(), file);
            }
            if (f.reference() && f.keyLength() > 0) {
                Path ksds = work.resolve(f.dd() + ".fixture.ksds");
                GnuCobol.loadKsds(work, f.dd(), file, ksds, f.lrecl(), 0, f.keyLength());
                dds.put(f.dd(), ksds);
            } else if (f.reference()) {
                dds.put(f.dd(), file);
            }
        }
        job.outputs().forEach(dd -> dds.put(dd, reference.resolve(dd)));
        GnuCobol.Run cobol = GnuCobol.run(exe, dds, null);
        Files.writeString(root.resolve("reference.sysout"), cobol.output(), StandardCharsets.ISO_8859_1);
        assertThat(cobol.exitCode()).as("GnuCOBOL " + job.job() + " RC:\n" + tail(cobol.output())).isZero();
        for (Ksds k : job.ksds()) {
            GnuCobol.unloadKsds(work, k.name(), dds.get(k.dd()), reference.resolve("ASCII").resolve(asciiName(k)),
                    k.lrecl(), k.keyOffset(), k.keyLength(), k.altOffset(), k.altLength());
            if (k.asciiFile() != null) {
                keepLineFraming(reference.resolve("ASCII").resolve(asciiName(k)),
                        data.resolve("ASCII").resolve(k.asciiFile()), k.lrecl());
            }
        }

        // Java: s3.3 load, s3.4 unload as the job's KSDS input, the job, s3.4 unload of the KSDS state
        // --replace also clears account.interest_cycles, so every run's INTCALC charges the same PARM month again
        dataLoader("--source=ASCII", "--replace", "--data-dir=" + data);
        Path input = root.resolve("java-input");
        // before the job the unload must round-trip the samples exactly (reviewed masks only), or the inputs differ
        dataLoader("--source=ASCII", "--data-dir=" + data, "--unload=" + input);
        List<String> batch = new ArrayList<>(List.of(JAVA, "-jar", jar("batch-service").toString(),
                "--job=" + job.job(), "--param=GOLDEN=" + job.name()));
        for (Ksds k : job.ksds()) {
            if (k.asciiFile() != null) {
                batch.add("--dd=" + k.dd() + "=" + input.resolve("ASCII").resolve(k.asciiFile()));
            }
        }
        // input DDs are opened INPUT by the COBOL program: the Java job must leave them unchanged
        Map<Path, byte[]> inputs = new java.util.LinkedHashMap<>();
        for (Ksds k : job.ksds()) {
            if (k.asciiFile() != null) {
                Path file = input.resolve("ASCII").resolve(k.asciiFile());
                inputs.put(file, Files.readAllBytes(file));
            }
        }
        for (Map.Entry<String, Path> f : javaFixtures.entrySet()) {
            batch.add("--dd=" + f.getKey() + "=" + f.getValue());
            inputs.put(f.getValue(), Files.readAllBytes(f.getValue()));
        }
        job.outputs().forEach(dd -> batch.add("--dd=" + dd + "=" + javaOut.resolve(dd)));
        batch.addAll(job.javaArgs());
        Map<String, String> batchEnv = new HashMap<>(Map.of(
                "SPRING_DATASOURCE_URL", ENV.get("CARDDEMO_DB_URL"),
                "SPRING_DATASOURCE_USERNAME", CarddemoPostgres.username("batch"),
                "SPRING_DATASOURCE_PASSWORD", CarddemoPostgres.password("batch"),
                "CARDDEMO_BATCH_DATASETS_ROOT", work.resolve("datasets").toString()));
        List<Process> services = new ArrayList<>();
        GnuCobol.Run javaRun;
        try {
            Map<String, String> serviceEnv = new HashMap<>();
            if (!job.services().isEmpty()) {
                // /internal/v1 needs a service JWT (ADR-0008 / architecture §10): auth-service with a generated key and
                // batch-service client secret, both passed through env as Compose and CI do.
                String batchSecret = ServiceTokenFixture.clientSecret();
                String auth = startService("auth", root.resolve("auth-service.log"), services, Map.of(
                        "CARDDEMO_AUTH_SIGNINGKEY", ServiceTokenFixture.signingKeyPem(),
                        "CARDDEMO_AUTH_CLIENTS_BATCH_SECRET", batchSecret));
                serviceEnv.put("CARDDEMO_INTERNALAUTH_JWKSURI", auth + "/.well-known/jwks.json");
                batchEnv.put("CARDDEMO_INTERNALAUTH_TOKENURI", auth + "/oauth2/token");
                batchEnv.put("CARDDEMO_INTERNALAUTH_CLIENTSECRET", batchSecret);
            }
            for (String service : job.services()) {
                String url = startService(service, root.resolve(service + "-service.log"), services, serviceEnv);
                batchEnv.put("CARDDEMO_BATCH_" + service.toUpperCase(Locale.ROOT) + "_SERVICE_URL", url);
            }
            javaRun = GnuCobol.exec(batch, batchEnv, null, work);
        } finally {
            for (Process p : services) {
                p.destroy();
                if (!p.waitFor(30, java.util.concurrent.TimeUnit.SECONDS)) {
                    p.destroyForcibly();
                }
            }
        }
        Files.writeString(root.resolve("java.log"), javaRun.output(), StandardCharsets.UTF_8);
        assertThat(javaRun.exitCode()).as("Java " + job.job() + " RC:\n" + tail(javaRun.output())).isZero();
        for (Map.Entry<Path, byte[]> in : inputs.entrySet()) {
            assertThat(in.getKey()).as("Java " + job.job() + " changed its input " + in.getKey().getFileName())
                    .isRegularFile().hasBinaryContent(in.getValue());
        }
        dataLoader(8, "--source=ASCII", "--data-dir=" + data, "--unload=" + javaOut);
        dataLoader("--source=ASCII", "--data-dir=" + data, "--unload=" + javaOut, "--unload-outputs");

        GnuCobol.Run check = GnuCobol.exec(List.of(JAVA, "-jar", jar("data-loader").toString(),
                "--golden=" + spec, "--reference=" + reference, "--actual=" + javaOut),
                Map.of(), null, work);
        String report = check.output().lines().filter(l -> !l.startsWith("NOTE: Picked up JDK_JAVA_OPTIONS"))
                .collect(Collectors.joining("\n", "", "\n"));
        Files.writeString(TARGET.resolve(job.name() + ".txt"), report, StandardCharsets.UTF_8);
        System.out.println("golden set " + job.name() + ":\n" + report);
        assertThat(check.exitCode()).as("g-harness " + job.name() + ":\n" + report).isZero();
        return report;
    }

    /** The job's sources, each {@link SourcePatch}ed source replaced by a checked, patched copy in {@code work}. */
    private static List<Path> patched(Path work, GoldenJob job) throws IOException {
        List<Path> sources = new ArrayList<>();
        for (Path source : job.sources()) {
            List<SourcePatch> patches = job.extras().patches().stream()
                    .filter(p -> source.endsWith(p.source())).toList();
            if (patches.isEmpty()) {
                sources.add(source);
                continue;
            }
            List<String> lines = new ArrayList<>(Files.readAllLines(source, StandardCharsets.ISO_8859_1));
            for (SourcePatch p : patches) {
                assertThat(lines.get(p.first() - 1).trim()).as("patch " + p.reason() + " at " + source + ":" + p.first())
                        .startsWith(p.firstText());
                assertThat(lines.get(p.last() - 1).trim()).as("patch " + p.reason() + " at " + source + ":" + p.last())
                        .startsWith(p.lastText());
                for (int i = p.first() - 1; i < p.last(); i++) {
                    String line = lines.get(i);
                    lines.set(i, line.length() < 7 ? line : line.substring(0, 6) + "*" + line.substring(7));
                }
            }
            Path copy = Files.createDirectories(work.resolve("patched")).resolve(source.getFileName());
            Files.write(copy, lines, StandardCharsets.ISO_8859_1);
            sources.add(copy);
        }
        return sources;
    }

    /**
     * A copy of app/data built by {@code prepare} (if any), then with edited files; the rest of app/ (cpy, ...) is
     * linked, as the loader reads data/../cpy.
     */
    private static Path editedData(Path app, Map<String, UnaryOperator<String>> edits, DataStep prepare)
            throws Exception {
        Path data = app.resolve(DATA.getFileName());
        Path ascii = Files.createDirectories(data.resolve("ASCII"));
        try (var siblings = Files.list(DATA.getParent())) {
            for (Path sibling : siblings.filter(p -> !p.getFileName().equals(DATA.getFileName())).toList()) {
                Files.createSymbolicLink(app.resolve(sibling.getFileName()), sibling);
            }
        }
        try (var files = Files.list(DATA.resolve("ASCII"))) {
            for (Path file : files.filter(Files::isRegularFile).toList()) {
                Files.copy(file, ascii.resolve(file.getFileName()));
            }
        }
        if (prepare != null) {
            prepare.prepare(ascii, Files.createDirectories(app.resolveSibling("prepare")));
        }
        for (Map.Entry<String, UnaryOperator<String>> edit : edits.entrySet()) {
            Path file = ascii.resolve(edit.getKey());
            List<String> lines = Files.readAllLines(file, StandardCharsets.ISO_8859_1).stream().map(edit.getValue())
                    .toList();
            Files.write(file, lines, StandardCharsets.ISO_8859_1);
        }
        return data;
    }

    /**
     * POSTTRAN (CBTRN02C) under GnuCOBOL on the sample DALYTRAN (RECFM=F, 350): its ACCTDATA and TCATBALF replace the
     * copies in {@code ascii}. CBTRN02C ends RC 4 when it rejected transactions, as the samples make it do.
     */
    static void postTran(Path ascii, Path work) throws Exception {
        Path exe = GnuCobol.compile(work, "POSTTRAN", List.of(GnuCobol.REPO.resolve("app/cbl/CBTRN02C.cbl"),
                GnuCobol.SHIMS.resolve("CEE3ABD.c")));
        StringBuilder dalytran = new StringBuilder();
        for (String line : Files.readAllLines(ascii.resolve("dailytran.txt"), StandardCharsets.ISO_8859_1)) {
            String record = line.endsWith("\r") ? line.substring(0, line.length() - 1) : line;
            dalytran.append(String.format("%-350.350s", record));
        }
        Path dalytranFile = Files.writeString(work.resolve("DALYTRAN"), dalytran, StandardCharsets.ISO_8859_1);
        Path empty = Files.createFile(work.resolve("TRANSACT.empty"));
        Map<String, Path> dds = new LinkedHashMap<>();
        dds.put("DALYTRAN", dalytranFile);
        dds.put("DALYREJS", work.resolve("DALYREJS"));
        record File(String dd, String name, Path source, int lrecl, int keyLength) {
        }
        List<File> ksds = List.of(new File("TRANFILE", "TRANSACT", empty, 350, 16),
                new File("XREFFILE", "CARDXREF", ascii.resolve("cardxref.txt"), 50, 16),
                new File("ACCTFILE", "ACCTDATA", ascii.resolve("acctdata.txt"), 300, 11),
                new File("TCATBALF", "TCATBALF", ascii.resolve("tcatbal.txt"), 50, 17));
        for (File f : ksds) {
            Path file = work.resolve(f.name() + ".ksds");
            GnuCobol.loadKsds(work, f.name(), f.source(), file, f.lrecl(), 0, f.keyLength());
            dds.put(f.dd(), file);
        }
        GnuCobol.Run run = GnuCobol.run(exe, dds, null);
        Files.writeString(work.resolve("POSTTRAN.sysout"), run.output(), StandardCharsets.ISO_8859_1);
        assertThat(run.exitCode()).as("GnuCOBOL POSTTRAN RC:\n" + tail(run.output())).isIn(0, 4);
        for (File f : ksds.subList(2, 4)) {
            GnuCobol.unloadKsds(work, f.name(), dds.get(f.dd()), f.source(), f.lrecl(), 0, f.keyLength());
        }
    }

    /**
     * REPRO under COB_LS_FIXED pads every unloaded line to LRECL; a record the job left as it was keeps the sample's own
     * line (cardxref.txt drops CARD-XREF-RECORD's trailing FILLER), as the s3.4 unload does from its source forms.
     * Only trailing-space framing is restored: any byte the job changed still differs.
     */
    static void keepLineFraming(Path unloaded, Path source, int lrecl) throws IOException {
        Map<String, String> framed = new HashMap<>();
        for (String line : Files.readAllLines(source, StandardCharsets.ISO_8859_1)) {
            if (line.length() < lrecl) {
                framed.putIfAbsent(String.format("%-" + lrecl + "s", line), line);
            }
        }
        if (!framed.isEmpty()) {
            List<String> lines = Files.readAllLines(unloaded, StandardCharsets.ISO_8859_1).stream()
                    .map(line -> framed.getOrDefault(line, line)).toList();
            Files.write(unloaded, lines, StandardCharsets.ISO_8859_1);
        }
    }

    /** Starts {@code <service>-service.jar} on a free port with its own DB role; returns its base URL once healthy. */
    private static String startService(String service, Path log, List<Process> started, Map<String, String> env)
            throws Exception {
        int port;
        try (ServerSocket socket = new ServerSocket(0)) {
            port = socket.getLocalPort();
        }
        ProcessBuilder builder = new ProcessBuilder(JAVA, "-jar", jar(service + "-service").toString(),
                "--server.port=" + port);
        builder.environment().put("SPRING_DATASOURCE_URL", ENV.get("CARDDEMO_DB_URL"));
        builder.environment().put("SPRING_DATASOURCE_USERNAME", CarddemoPostgres.username(service));
        builder.environment().put("SPRING_DATASOURCE_PASSWORD", CarddemoPostgres.password(service));
        builder.environment().putAll(env);
        builder.redirectErrorStream(true).redirectOutput(log.toFile());
        Process process = builder.start();
        started.add(process);
        String url = "http://localhost:" + port;
        HttpClient http = HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(2)).build();
        long deadline = System.nanoTime() + Duration.ofSeconds(120).toNanos();
        while (System.nanoTime() < deadline) {
            assertThat(process.isAlive()).as(service + "-service exited:\n" + tail(Files.readString(log))).isTrue();
            try {
                HttpResponse<String> health = http.send(HttpRequest.newBuilder(URI.create(url + "/actuator/health"))
                        .timeout(Duration.ofSeconds(2)).build(), HttpResponse.BodyHandlers.ofString());
                if (health.statusCode() == 200) {
                    return url;
                }
            } catch (IOException e) {
                // not listening yet
            }
            Thread.sleep(500);
        }
        throw new AssertionError(service + "-service not healthy after 120 s:\n" + tail(Files.readString(log)));
    }

    private static String asciiName(Ksds k) {
        return k.asciiFile() != null ? k.asciiFile() : k.name().toLowerCase(Locale.ROOT) + ".txt";
    }

    private static void dataLoader(String... args) throws IOException, InterruptedException {
        dataLoader(0, args);
    }

    /**
     * Runs {@code java -jar data-loader.jar}; {@code allowed} is a second accepted exit code: an unload after a batch
     * job differs from the sample files it is compared with (g-roundtrip, exit 8) wherever the job updated a row.
     */
    private static void dataLoader(int allowed, String... args) throws IOException, InterruptedException {
        List<String> command = new ArrayList<>(List.of(JAVA, "-jar", jar("data-loader").toString()));
        command.addAll(List.of(args));
        GnuCobol.Run run = GnuCobol.exec(command, ENV, null, TARGET);
        assertThat(run.exitCode()).as(String.join(" ", args) + ":\n" + tail(run.output())).isIn(0, allowed);
    }

    private static Path jar(String module) {
        Path jar = CarddemoPaths.find("modernization/" + module).resolve("target/" + module + ".jar");
        assertThat(jar).as("package " + module + " first (mvn -pl verification -am verify)").isRegularFile();
        return jar;
    }

    private static String tail(String text) {
        return text.length() <= 4000 ? text : "..." + text.substring(text.length() - 4000);
    }

    private static void deleteTree(Path root) throws IOException {
        if (Files.exists(root)) {
            try (var paths = Files.walk(root)) {
                for (Path p : paths.sorted(Comparator.reverseOrder()).toList()) {
                    Files.delete(p);
                }
            }
        }
    }
}
