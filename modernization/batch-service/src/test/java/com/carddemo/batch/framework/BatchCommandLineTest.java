package com.carddemo.batch.framework;

import java.io.IOException;
import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.stream.Collectors;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.springframework.batch.core.ExitStatus;
import org.springframework.batch.core.job.parameters.JobParameter;
import org.springframework.batch.core.job.parameters.JobParameters;
import org.springframework.boot.DefaultApplicationArguments;

class BatchCommandLineTest {

    @Test
    void parmAndParamsIdentifyTheInstanceDdAndSysinDoNot(@TempDir Path dir) throws Exception {
        Path sysin = Files.writeString(dir.resolve("sysin"), "START-DATE=2022-01-01\n");
        BatchCommandLine command = BatchCommandLine.parse(new DefaultApplicationArguments(
                "--job=INTCALC", "--parm=2022071800", "--param=REQUEST-ID=42",
                "--dd=TRANSACT=AWS.M2.CARDDEMO.SYSTRAN(+1)", "--dd=DATEPARM=/data/dateparm", "--sysin=" + sysin));

        assertThat(command.job()).isEqualTo("INTCALC");
        JobParameters parameters = command.toJobParameters();
        assertThat(parameters.getString("PARM")).isEqualTo("2022071800");
        assertThat(parameters.getString("DD.TRANSACT")).isEqualTo("AWS.M2.CARDDEMO.SYSTRAN(+1)");
        assertThat(parameters.getString("SYSIN")).isEqualTo("START-DATE=2022-01-01\n");
        assertThat(parameters.getIdentifyingParameters().stream().map(JobParameter::name).collect(Collectors.toSet()))
                .containsExactlyInAnyOrder("PARM", "REQUEST-ID");
    }

    @Test
    void invalidArgumentsAreRejectedBeforeAnythingRuns(@TempDir Path dir) throws IOException {
        assertThatThrownBy(() -> parse("--job=posttran")).hasMessageContaining("JCL member name");
        assertThatThrownBy(() -> parse("--job=TOOLONGNAME")).hasMessageContaining("JCL member name");
        assertThatThrownBy(() -> parse("--parm=x")).hasMessageContaining("--job");
        assertThatThrownBy(() -> parse("--job=POSTTRAN", "--dd=DALYTRAN")).hasMessageContaining("NAME=VALUE");
        assertThatThrownBy(() -> parse("--job=POSTTRAN", "--dd=A=1", "--dd=A=2")).hasMessageContaining("more than once");
        assertThatThrownBy(() -> parse("--job=POSTTRAN", "--param=PARM=1")).hasMessageContaining("--param name");
        assertThatThrownBy(() -> parse("--job=POSTTRAN", "--parm=" + "9".repeat(101))).hasMessageContaining("JCL limit");
        assertThatThrownBy(() -> parse("--job=POSTTRAN", "--sysin=/no/such/file")).hasMessageContaining("cannot be read");
        Path huge = Files.write(dir.resolve("huge"), new byte[10_001]);
        assertThatThrownBy(() -> parse("--job=POSTTRAN", "--sysin=" + huge)).hasMessageContaining("longer than 2500");
        assertThatThrownBy(() -> parse("--job=POSTTRAN", "--dds=X=1")).hasMessageContaining("unknown option --dds");
        assertThatThrownBy(() -> parse("--job=POSTTRAN", "--sysin", "/tmp/sysin"))
                .hasMessageContaining("unexpected argument /tmp/sysin");
        assertThatThrownBy(() -> parse("--job=POSTTRAN", "--dd")).hasMessageContaining("--dd needs a value");
        assertThatThrownBy(() -> parse("--job=POSTTRAN", "--parm=")).hasMessageContaining("--parm needs a value");
    }

    @Test
    void jobLaunchIsDetectedFromTheRawArguments() {
        assertThat(BatchCommandLine.isJobLaunch(new String[] {"--job=POSTTRAN"})).isTrue();
        assertThat(BatchCommandLine.isJobLaunch(new String[] {"--server.port=0"})).isFalse();
        assertThat(BatchCommandLine.isJobLaunch(new String[] {"--dd=DALYTRAN=/x"})).as("no --job: still a launch")
                .isTrue();
    }

    @Test
    void exitStatusMapsToReturnCode() {
        assertThat(ReturnCode.exitCode(4)).isEqualTo("RC0004");
        assertThat(ReturnCode.fromExitStatus(new ExitStatus("RC0012"))).isEqualTo(12);
        assertThat(ReturnCode.fromExitStatus(new ExitStatus("ABEND"))).isEqualTo(16);
        assertThat(ReturnCode.fromExitStatus(ExitStatus.STOPPED)).isEqualTo(16);
        assertThat(ReturnCode.fromExitStatus(ExitStatus.COMPLETED)).isEqualTo(16);
        assertThat(ReturnCode.processExitCode(4)).isEqualTo(4);
        assertThat(ReturnCode.processExitCode(256)).as("8-bit exit status must not wrap to 0").isEqualTo(255);
        assertThat(ReturnCode.processExitCode(4095)).isEqualTo(255);
    }

    private static BatchCommandLine parse(String... args) {
        return BatchCommandLine.parse(new DefaultApplicationArguments(args));
    }
}
