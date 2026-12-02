package com.carddemo.verification;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.common.testsupport.CarddemoPaths;
import com.carddemo.common.testsupport.CarddemoPostgres;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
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
    record Ksds(String dd, String name, String asciiFile, int lrecl, int keyOffset, int keyLength) {
    }

    /**
     * One batch program of the golden set: COBOL sources (main program first, then shims), the KSDS it reads or
     * updates, its sequential output DDs, and the Java job's extra arguments.
     */
    record GoldenJob(String job, List<Path> sources, List<Ksds> ksds, List<String> outputs, List<String> javaArgs) {
    }

    static final List<Ksds> STATE = List.of(
            new Ksds("ACCTFILE", "ACCTDATA", "acctdata.txt", 300, 0, 11),
            new Ksds("TRANFILE", "TRANSACT", null, 350, 0, 16));

    static final GoldenJob READACCT = new GoldenJob("READACCT",
            List.of(GnuCobol.REPO.resolve("app/cbl/CBACT01C.cbl"), GnuCobol.SHIMS.resolve("COBDATFT.cbl"),
                    GnuCobol.SHIMS.resolve("CEE3ABD.c")),
            STATE, List.of("OUTFILE", "ARRYFILE", "VBRCFILE"), List.of());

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
        Path root = TARGET.resolve(job.job());
        deleteTree(root);
        Path work = Files.createDirectories(root.resolve("work"));
        Path reference = Files.createDirectories(root.resolve("reference"));
        Path javaOut = Files.createDirectories(root.resolve("java"));

        // GnuCOBOL reference: KSDS loaded from app/data/ASCII, program run, KSDS state unloaded
        Path exe = GnuCobol.compile(work, job.job(), job.sources());
        Map<String, Path> dds = new LinkedHashMap<>();
        for (Ksds k : job.ksds()) {
            Path source = k.asciiFile() == null ? Files.createFile(work.resolve(k.name() + ".empty"))
                    : DATA.resolve("ASCII").resolve(k.asciiFile());
            Path ksds = work.resolve(k.name() + ".ksds");
            GnuCobol.loadKsds(work, k.name(), source, ksds, k.lrecl(), k.keyOffset(), k.keyLength());
            dds.put(k.dd(), ksds);
        }
        job.outputs().forEach(dd -> dds.put(dd, reference.resolve(dd)));
        GnuCobol.Run cobol = GnuCobol.run(exe, dds, null);
        Files.writeString(root.resolve("reference.sysout"), cobol.output(), StandardCharsets.ISO_8859_1);
        assertThat(cobol.exitCode()).as("GnuCOBOL " + job.job() + " RC:\n" + tail(cobol.output())).isZero();
        for (Ksds k : job.ksds()) {
            GnuCobol.unloadKsds(work, k.name(), dds.get(k.dd()), reference.resolve("ASCII").resolve(asciiName(k)),
                    k.lrecl(), k.keyOffset(), k.keyLength());
        }

        // Java: s3.3 load, s3.4 unload as the job's KSDS input, the job, s3.4 unload of the KSDS state
        dataLoader("--source=ASCII", "--replace", "--data-dir=" + DATA);
        Path input = root.resolve("java-input");
        dataLoader(8, "--source=ASCII", "--data-dir=" + DATA, "--unload=" + input);
        List<String> batch = new ArrayList<>(List.of(JAVA, "-jar", jar("batch-service").toString(),
                "--job=" + job.job()));
        for (Ksds k : job.ksds()) {
            if (k.asciiFile() != null) {
                batch.add("--dd=" + k.dd() + "=" + input.resolve("ASCII").resolve(k.asciiFile()));
            }
        }
        job.outputs().forEach(dd -> batch.add("--dd=" + dd + "=" + javaOut.resolve(dd)));
        batch.addAll(job.javaArgs());
        Map<String, String> batchEnv = Map.of(
                "SPRING_DATASOURCE_URL", ENV.get("CARDDEMO_DB_URL"),
                "SPRING_DATASOURCE_USERNAME", CarddemoPostgres.username("batch"),
                "SPRING_DATASOURCE_PASSWORD", CarddemoPostgres.password("batch"),
                "CARDDEMO_BATCH_DATASETS_ROOT", work.resolve("datasets").toString());
        GnuCobol.Run javaRun = GnuCobol.exec(batch, batchEnv, null, work);
        Files.writeString(root.resolve("java.log"), javaRun.output(), StandardCharsets.UTF_8);
        assertThat(javaRun.exitCode()).as("Java " + job.job() + " RC:\n" + tail(javaRun.output())).isZero();
        dataLoader(8, "--source=ASCII", "--data-dir=" + DATA, "--unload=" + javaOut);
        dataLoader("--source=ASCII", "--data-dir=" + DATA, "--unload=" + javaOut, "--unload-outputs");

        GnuCobol.Run check = GnuCobol.exec(List.of(JAVA, "-jar", jar("data-loader").toString(),
                "--golden=" + spec, "--reference=" + reference, "--actual=" + javaOut),
                Map.of(), null, work);
        String report = check.output().lines().filter(l -> !l.startsWith("NOTE: Picked up JDK_JAVA_OPTIONS"))
                .collect(Collectors.joining("\n", "", "\n"));
        Files.writeString(TARGET.resolve(job.job() + ".txt"), report, StandardCharsets.UTF_8);
        System.out.println("golden set " + job.job() + ":\n" + report);
        assertThat(check.exitCode()).as("g-harness " + job.job() + ":\n" + report).isZero();
        return report;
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
