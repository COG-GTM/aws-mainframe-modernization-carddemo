package com.aws.carddemo.batch;

import static org.assertj.core.api.Assertions.assertThat;

import com.aws.carddemo.repository.AccountRepository;
import com.aws.carddemo.repository.DailyRejectRepository;
import com.aws.carddemo.repository.TransactionRepository;
import com.aws.carddemo.repository.UserSecurityRepository;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermission;
import java.util.Map;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;

/** Runs the migrated JCL flows end to end against the repository's VSAM sample data (app/data/ASCII). */
@SpringBootTest(properties = {"carddemo.seed.enabled=true",
        "spring.datasource.url=jdbc:h2:mem:batch;DB_CLOSE_DELAY=-1;MODE=PostgreSQL",
        "carddemo.batch.output-dir=target/test-output",
        "carddemo.seed.admin-password=${random.uuid}", "carddemo.seed.user-password=${random.uuid}"})
class BatchJobsIntegrationTest {

    @Autowired BatchJobService batch;
    @Autowired TransactionRepository transactions;
    @Autowired DailyRejectRepository rejects;
    @Autowired UserSecurityRepository users;
    @Autowired AccountRepository accounts;

    @Test
    void nightlyCyclePostsInterestsAndCreatesStatements() throws Exception {
        assertThat(users.count()).isEqualTo(10);

        JobRunResponse post = batch.run(BatchJobsConfig.POST_TRANSACTIONS, Map.of());
        assertThat(post.status()).isEqualTo("COMPLETED");
        assertThat(post.exitCode()).isEqualTo("COMPLETED_WITH_REJECTS");
        Map<String, Object> results = post.steps().get(0).results();
        assertThat(((Number) results.get("posted")).intValue() + ((Number) results.get("rejects")).intValue())
                .isEqualTo(300);
        assertThat(rejects.findByJobExecutionIdOrderById(post.executionId()))
                .hasSize(((Number) results.get("rejects")).intValue())
                .allSatisfy(r -> assertThat(r.getReasonCode()).isIn(100, 101, 102, 103));

        var balanceAfterPosting = accounts.findById(1L).orElseThrow().getCurrentBalance();
        JobRunResponse rerun = batch.run(BatchJobsConfig.POST_TRANSACTIONS, Map.of());
        assertThat(rerun.status()).isEqualTo("FAILED");
        assertThat(accounts.findById(1L).orElseThrow().getCurrentBalance()).isEqualByComparingTo(balanceAfterPosting);

        JobRunResponse interest = batch.run(BatchJobsConfig.INTEREST_CALCULATION, Map.of("parmDate", "2022-07-01"));
        assertThat(interest.status()).isEqualTo("COMPLETED");
        var balanceAfterInterest = accounts.findById(1L).orElseThrow().getCurrentBalance();
        assertThat(batch.run(BatchJobsConfig.INTEREST_CALCULATION, Map.of("parmDate", "2022-07-01")).status())
                .isEqualTo("FAILED");
        assertThat(accounts.findById(1L).orElseThrow().getCurrentBalance()).isEqualByComparingTo(balanceAfterInterest);
        assertThat(transactions.findById("2022-07-01000001")).isPresent();

        JobRunResponse stmt = batch.run(BatchJobsConfig.STATEMENTS, Map.of());
        assertThat(stmt.status()).isEqualTo("COMPLETED");
        String text = Files.readString(Path.of("target/test-output/STATEMNT.PS.txt"));
        assertThat(text).contains("START OF STATEMENT").contains("TRANSACTION SUMMARY").contains("Total EXP:");

        JobRunResponse report = batch.run(BatchJobsConfig.TRANSACTION_REPORT,
                Map.of("startDate", "2000-01-01", "endDate", "2099-12-31"));
        assertThat(report.status()).isEqualTo("COMPLETED");
        String reportFile = (String) report.steps().get(0).results().get("reportFile");
        assertThat(reportFile).matches(".*TRANREPT\\.D\\d{14}\\" + String.format(".G%04dV00.txt", report.executionId()));
        assertThat(Files.readString(Path.of(reportFile))).contains("Grand Total");

        JobRunResponse export = batch.run(BatchJobsConfig.EXPORT, Map.of("file", "export.jsonl"));
        assertThat(export.status()).isEqualTo("COMPLETED");
        if (java.nio.file.FileSystems.getDefault().supportedFileAttributeViews().contains("posix")) {
            assertThat(Files.getPosixFilePermissions(Path.of("target/test-output/export.jsonl")))
                    .containsExactlyInAnyOrder(PosixFilePermission.OWNER_READ, PosixFilePermission.OWNER_WRITE);
        }
        assertThat(batch.run(BatchJobsConfig.EXPORT, Map.of("file", "../../outside.jsonl")).status())
                .isEqualTo("FAILED");
        assertThat(Path.of("outside.jsonl")).doesNotExist();
        assertThat(batch.run(BatchJobsConfig.POST_TRANSACTIONS, Map.of("inputFile", "http://example.com/x")).status())
                .isEqualTo("FAILED");
        JobRunResponse imp = batch.run(BatchJobsConfig.IMPORT, Map.of("file", "export.jsonl"));
        assertThat(imp.status()).isEqualTo("COMPLETED");
        assertThat(imp.steps().get(0).results()).containsKey("skippedExisting").doesNotContainKey("A");
    }
}
