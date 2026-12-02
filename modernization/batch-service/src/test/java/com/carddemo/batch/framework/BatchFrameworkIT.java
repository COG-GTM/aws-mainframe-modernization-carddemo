package com.carddemo.batch.framework;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.batch.BatchServiceApplication;
import com.carddemo.common.testsupport.CarddemoPostgres;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Comparator;
import java.util.List;
import java.util.Map;
import java.util.UUID;
import java.util.stream.Collectors;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.batch.core.BatchStatus;
import org.springframework.batch.core.job.JobExecution;
import org.springframework.batch.core.repository.JobRepository;
import org.springframework.batch.core.step.StepExecution;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.DefaultApplicationArguments;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.boot.test.system.CapturedOutput;
import org.springframework.boot.test.system.OutputCaptureExtension;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;

/** RC, abend, restart and GDG behaviour of the framework, proven on {@link SampleJobConfiguration} (PostgreSQL 16). */
@SpringBootTest(classes = {BatchServiceApplication.class, SampleJobConfiguration.class},
        webEnvironment = SpringBootTest.WebEnvironment.NONE)
@ExtendWith(OutputCaptureExtension.class)
class BatchFrameworkIT {

    private static final Path DATASETS;

    static {
        try {
            DATASETS = Files.createTempDirectory("carddemo-datasets");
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
    GdgCatalog catalog;

    @Autowired
    JobRepository jobRepository;

    @Autowired
    JdbcTemplate jdbc;

    @BeforeEach
    void defineSampleGdg() {
        jdbc.update("insert into batch.gdg_base (name, gdg_limit, scratch, record_format, lrecl, defined_by) "
                + "values (?, 2, true, 'FB', ?, 'DEFGDGB') on conflict (name) do nothing",
                SampleJobConfiguration.BASE, SampleJobConfiguration.LRECL);
    }

    @ParameterizedTest(name = "PARM RC={0}")
    @ValueSource(ints = {0, 4, 8, 12})
    void stepReturnCodeBecomesTheProcessExitCode(int rc) throws IOException {
        BatchRunResult result = launch("--parm=RC=" + String.format("%04d", rc), "--dd=SYSUT1=" + input("NNN"));

        assertThat(result.returnCode()).isEqualTo(rc);
        JobExecution execution = result.execution();
        assertThat(execution.getStatus()).isEqualTo(BatchStatus.COMPLETED);
        assertThat(execution.getExitStatus().getExitCode()).isEqualTo(String.format("RC%04d", rc));
        assertThat(stepExitCodes(execution)).containsExactly(Map.entry("STEP05", "COMPLETED RC0000"),
                Map.entry("STEP10", "COMPLETED RC0000"), Map.entry("STEP15", "COMPLETED RC0000"),
                Map.entry("STEP20", String.format("COMPLETED RC%04d", rc)));
        Generation generation = ownGeneration(execution);
        assertThat(generation.status()).isEqualTo(Generation.Status.CATALOGED);
        assertThat(catalog.resolve(SampleJobConfiguration.BASE, 0)).contains(generation);
        assertThat(Files.readAllBytes(generation.path())).isEqualTo(records("NNN"));
        assertThat(workDataset()).isEqualTo(records("NNN"));
    }

    @Test
    void jobEndsWithTheHighestStepReturnCode() throws IOException {
        // Empty input: IDCAMS REPRO in STEP15 ends with RC 4.
        assertThat(launch("--parm=RC=0000", "--dd=SYSUT1=" + input("")).returnCode()).isEqualTo(4);
        assertThat(launch("--parm=RC=0008", "--dd=SYSUT1=" + input("")).returnCode()).isEqualTo(8);
    }

    @Test
    void abendInAChunkRestartsAfterTheLastCommittedChunk(CapturedOutput output) throws IOException {
        Path in = input("NNNNANNNNN");
        String[] args = {"--job=SAMPLEJB", "--parm=RC=0000", "--param=RUN=" + UUID.randomUUID(), "--dd=SYSUT1=" + in};

        BatchRunResult first = runner.run(BatchCommandLine.parse(new DefaultApplicationArguments(args)));

        assertThat(first.returnCode()).isEqualTo(ReturnCode.ABEND);
        assertThat(first.execution().getStatus()).isEqualTo(BatchStatus.FAILED);
        assertThat(first.execution().getExitStatus().getExitCode()).isEqualTo("ABEND");
        assertThat(output).contains("JOB SAMPLEJB STEP STEP10 ABEND U0999 PROGRAM SAMPLEJB PARAGRAPH 1000-VALIDATE")
                .contains("JOB SAMPLEJB ENDED ABEND U0999");
        StepExecution failed = step(first.execution(), "STEP10");
        assertThat(failed.getStatus()).isEqualTo(BatchStatus.FAILED);
        assertThat(failed.getWriteCount()).isEqualTo(SampleJobConfiguration.CHUNK);
        Generation pending = ownGeneration(first.execution());
        assertThat(pending.status()).isEqualTo(Generation.Status.PENDING);
        assertThat(catalog.resolve(SampleJobConfiguration.BASE, 0).map(Generation::id)).isNotEqualTo(java.util.Optional.of(pending.id()));

        Files.write(in, records("NNNNNNNNNN"));
        BatchRunResult restart = runner.run(BatchCommandLine.parse(new DefaultApplicationArguments(args)));

        assertThat(restart.returnCode()).isZero();
        assertThat(restart.execution().getJobInstanceId()).isEqualTo(first.execution().getJobInstanceId());
        assertThat(stepExitCodes(restart.execution())).containsOnlyKeys("STEP10", "STEP15", "STEP20");
        assertThat(step(restart.execution(), "STEP10").getReadCount()).isEqualTo(10 - SampleJobConfiguration.CHUNK);
        Generation cataloged = ownGeneration(restart.execution());
        assertThat(cataloged.id()).isEqualTo(pending.id());
        assertThat(cataloged.status()).isEqualTo(Generation.Status.CATALOGED);
        assertThat(Files.readAllBytes(cataloged.path())).isEqualTo(records("NNNNNNNNNN"));
        assertThat(workDataset()).isEqualTo(records("NNNNNNNNNN"));
    }

    @Test
    void abendInALaterStepRestartsFromThatStepAndKeepsEarlierReturnCodes(CapturedOutput output) throws IOException {
        Path sysin = Files.writeString(DATASETS.resolve("sysin-" + UUID.randomUUID()), "ABEND=0777\n");
        String run = "--param=RUN=" + UUID.randomUUID();
        String dd = "--dd=SYSUT1=" + input("");

        BatchRunResult first = launchExact(run, dd, "--parm=RC=0000", "--sysin=" + sysin);

        assertThat(first.returnCode()).isEqualTo(ReturnCode.ABEND);
        assertThat(output).contains("JOB SAMPLEJB STEP STEP20 ABEND U0777 PROGRAM SAMPLEJB PARAGRAPH 9000-FINISH");
        assertThat(stepExitCodes(first.execution())).containsEntry("STEP15", "COMPLETED RC0004")
                .containsEntry("STEP20", "ABEND");

        BatchRunResult restart = launchExact(run, dd, "--parm=RC=0000");

        assertThat(stepExitCodes(restart.execution())).containsOnlyKeys("STEP20");
        assertThat(restart.returnCode()).as("MAXCC keeps STEP15's RC 4 from the first execution").isEqualTo(4);
        assertThat(restart.execution().getExecutionContext().getString(JclJobListener.RUN_TIMESTAMP))
                .isEqualTo(first.execution().getExecutionContext().getString(JclJobListener.RUN_TIMESTAMP));
    }

    @Test
    void completedInstanceIsNotRunAgain(CapturedOutput output) throws IOException {
        String[] args = {"--param=RUN=" + UUID.randomUUID(), "--dd=SYSUT1=" + input("N")};
        assertThat(launchExact(args).returnCode()).isZero();

        BatchRunResult again = launchExact(args);

        assertThat(again.returnCode()).isEqualTo(ReturnCode.ABEND);
        assertThat(again.execution()).isNull();
        assertThat(again.notRunReason()).contains("already completed");
        assertThat(output).contains("JOB SAMPLEJB NOT RUN RC=16");
    }

    @Test
    void unboundRequiredDdIsNotRunBeforeAnyStep() throws IOException {
        launch("--dd=SYSUT1=" + input("NN"));

        BatchRunResult result = launchExact("--param=RUN=" + UUID.randomUUID());

        assertThat(result.returnCode()).isEqualTo(ReturnCode.ABEND);
        assertThat(result.execution()).isNull();
        assertThat(result.notRunReason()).contains("DD.SYSUT1");
        assertThat(workDataset()).as("STEP05 never ran, so the work cluster was not truncated").hasSize(2 * 10);
    }

    @Test
    void missingInputFileIsNotRun() {
        BatchRunResult result = launch("--dd=SYSUT1=" + DATASETS.resolve("no-such-file"));

        assertThat(result.returnCode()).isEqualTo(ReturnCode.ABEND);
        assertThat(result.execution()).isNull();
        assertThat(result.notRunReason()).contains("DD.SYSUT1 names no readable file");
    }

    @Test
    void uncaughtExceptionIsAnUnhandledConditionAbend(CapturedOutput output) throws IOException {
        BatchRunResult result = launch("--dd=SYSUT1=" + input("NX"));

        assertThat(result.returnCode()).isEqualTo(ReturnCode.ABEND);
        assertThat(output).contains("STEP STEP10 ABEND U4038 PROGRAM - PARAGRAPH -")
                .contains("IllegalStateException");
    }

    @Test
    void generationsBeyondTheLimitRollOffAndAreScratched() throws IOException {
        List<Generation> written = new java.util.ArrayList<>();
        for (int i = 0; i < 3; i++) {
            written.add(ownGeneration(launch("--dd=SYSUT1=" + input("N")).execution()));
        }

        Map<Long, Generation> now = catalog.generations(SampleJobConfiguration.BASE).stream()
                .collect(Collectors.toMap(Generation::id, g -> g));
        assertThat(now.get(written.get(0).id()).status()).isEqualTo(Generation.Status.ROLLED_OFF);
        assertThat(written.get(0).path()).doesNotExist();
        assertThat(catalog.resolve(SampleJobConfiguration.BASE, 0)).contains(now.get(written.get(2).id()));
        assertThat(catalog.resolve(SampleJobConfiguration.BASE, -1)).contains(now.get(written.get(1).id()));
        assertThat(catalog.resolve(SampleJobConfiguration.BASE, -2)).isEmpty();
        assertThat(written.get(2).dsn()).matches("CARDDEMO\\.SAMPLE\\.BKUP\\.G\\d{4}V00");
    }

    @Test
    void cliRunnerExitsWithTheJobReturnCode(CapturedOutput output) throws IOException {
        BatchCliRunner cli = new BatchCliRunner(runner);
        cli.run(new DefaultApplicationArguments("--job=SAMPLEJB", "--parm=RC=0008",
                "--param=RUN=" + UUID.randomUUID(), "--dd=SYSUT1=" + input("NN")));
        assertThat(cli.getExitCode()).isEqualTo(8);

        cli.run(new DefaultApplicationArguments("--job=NOSUCHJB"));
        assertThat(cli.getExitCode()).isEqualTo(ReturnCode.ABEND);
        assertThat(output).contains("JOB NOSUCHJB NOT RUN RC=16: no job NOSUCHJB");

        cli.run(new DefaultApplicationArguments("--job=FALSE"));
        assertThat(cli.getExitCode()).isEqualTo(ReturnCode.ABEND);
        assertThat(output).contains("JOB FALSE NOT RUN RC=16: no job FALSE");

        cli.run(new DefaultApplicationArguments("--server.port=0"));
        assertThat(cli.getExitCode()).as("no --job: server mode, nothing to run").isZero();

        cli.run(new DefaultApplicationArguments("--job=sample"));
        assertThat(cli.getExitCode()).isEqualTo(ReturnCode.ABEND);
        assertThat(output).contains("JOB NOT RUN RC=16: --job must be a JCL member name");
    }

    @Test
    void relativeGdgInputIsResolvedOncePerJobInstance() throws IOException {
        JobExecution reader = launch("--dd=SYSUT1=" + input("N")).execution();
        String zero = SampleJobConfiguration.BASE + "(0)";
        Path first = catalog.resolveReference(zero, reader.getJobInstanceId());

        Generation newer = ownGeneration(launch("--dd=SYSUT1=" + input("NN")).execution());

        assertThat(catalog.resolve(SampleJobConfiguration.BASE, 0).map(Generation::id)).contains(newer.id());
        assertThat(catalog.resolveReference(zero, reader.getJobInstanceId()))
                .as("a restart of the first instance keeps reading the generation it started on").isEqualTo(first);
        assertThat(catalog.resolveReference(zero, newer.jobInstanceId())).isEqualTo(newer.path());
    }

    private BatchRunResult launch(String... args) {
        String[] all = new String[args.length + 1];
        System.arraycopy(args, 0, all, 0, args.length);
        all[args.length] = "--param=RUN=" + UUID.randomUUID();
        return launchExact(all);
    }

    private BatchRunResult launchExact(String... args) {
        String[] all = new String[args.length + 1];
        all[0] = "--job=" + SampleJobConfiguration.JOB;
        System.arraycopy(args, 0, all, 1, args.length);
        return runner.run(BatchCommandLine.parse(new DefaultApplicationArguments(all)));
    }

    private static Path input(String flags) throws IOException {
        return Files.write(DATASETS.resolve("in-" + UUID.randomUUID()), records(flags));
    }

    /** One 10-byte record per flag: 5-digit sequence, the flag, 4 spaces. */
    private static byte[] records(String flags) {
        StringBuilder out = new StringBuilder();
        for (int i = 0; i < flags.length(); i++) {
            out.append(String.format("%05d%c    ", i + 1, flags.charAt(i)));
        }
        return out.toString().getBytes(StandardCharsets.US_ASCII);
    }

    private byte[] workDataset() {
        List<byte[]> rows = new JdbcWorkDataset(jdbc, SampleJobConfiguration.WORK).unload();
        byte[] out = new byte[rows.size() * SampleJobConfiguration.LRECL];
        for (int i = 0; i < rows.size(); i++) {
            System.arraycopy(rows.get(i), 0, out, i * SampleJobConfiguration.LRECL, SampleJobConfiguration.LRECL);
        }
        return out;
    }

    private Generation ownGeneration(JobExecution execution) {
        return catalog.ownGeneration(SampleJobConfiguration.BASE, execution.getJobInstanceId()).orElseThrow();
    }

    private static StepExecution step(JobExecution execution, String name) {
        return execution.getStepExecutions().stream().filter(s -> s.getStepName().equals(name)).findFirst()
                .orElseThrow();
    }

    private static Map<String, String> stepExitCodes(JobExecution execution) {
        return execution.getStepExecutions().stream()
                .sorted(Comparator.comparingLong(StepExecution::getId))
                .collect(Collectors.toMap(StepExecution::getStepName, s -> s.getStatus() == BatchStatus.COMPLETED
                                ? s.getExitStatus().getExitCode() + " " + s.getExitStatus().getExitDescription() : "ABEND",
                        (a, b) -> b, java.util.LinkedHashMap::new));
    }
}
