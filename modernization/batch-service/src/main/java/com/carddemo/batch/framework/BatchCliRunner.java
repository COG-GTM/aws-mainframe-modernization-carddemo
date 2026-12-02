package com.carddemo.batch.framework;

import com.carddemo.common.traceability.NoCobolSource;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.boot.ApplicationArguments;
import org.springframework.boot.ApplicationRunner;
import org.springframework.boot.ExitCodeGenerator;
import org.springframework.stereotype.Component;

/**
 * {@code java -jar batch-service.jar --job=NAME ...}: runs one job and hands its return code to
 * {@code SpringApplication.exit}, which {@code BatchServiceApplication.main} passes to {@code System.exit}.
 * Does nothing unless a batch option ({@code --job}, {@code --parm}, {@code --param}, {@code --dd}, {@code --sysin}) is given; the CLI relies on host access (L38).
 */
@Component
@NoCobolSource(reason = "Batch CLI trigger (ADR-0010)")
public class BatchCliRunner implements ApplicationRunner, ExitCodeGenerator {

    private static final Logger log = LoggerFactory.getLogger(BatchCliRunner.class);

    private final BatchJobRunner runner;
    private volatile int exitCode = ReturnCode.ABEND;

    public BatchCliRunner(BatchJobRunner runner) {
        this.runner = runner;
    }

    @Override
    public void run(ApplicationArguments args) {
        if (!BatchCommandLine.isJobLaunch(args)) {
            exitCode = ReturnCode.NORMAL;
            return;
        }
        exitCode = ReturnCode.ABEND;
        BatchCommandLine command;
        try {
            command = BatchCommandLine.parse(args);
        } catch (IllegalArgumentException e) {
            log.error("JOB NOT RUN RC={}: {}", ReturnCode.ABEND, e.getMessage());
            exitCode = ReturnCode.ABEND;
            return;
        }
        exitCode = ReturnCode.processExitCode(runner.run(command).returnCode());
    }

    @Override
    public int getExitCode() {
        return exitCode;
    }
}
