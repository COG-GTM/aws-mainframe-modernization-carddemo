package com.carddemo.dataloader;

import static org.assertj.core.api.Assertions.assertThat;

import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Map;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

class DataLoaderCliTest {

    private static int run(String... args) {
        PrintStream sink = new PrintStream(new ByteArrayOutputStream(), true, StandardCharsets.UTF_8);
        return DataLoaderCli.run(args, Map.of("CARDDEMO_DB_URL", "jdbc:postgresql://db:5432/carddemo")::get, sink, sink);
    }

    @Test
    void malformedOptionsAreUsageErrorsNotDefaults() {
        assertThat(run("--replace=false")).isEqualTo(DataLoaderCli.USAGE);
        assertThat(run("--sample-users=no")).isEqualTo(DataLoaderCli.USAGE);
        assertThat(run("--jdbc-url")).isEqualTo(DataLoaderCli.USAGE);
        assertThat(run("--jdbc-url=")).isEqualTo(DataLoaderCli.USAGE);
        assertThat(run("--source")).isEqualTo(DataLoaderCli.USAGE);
        assertThat(run("--bogus")).isEqualTo(DataLoaderCli.USAGE);
        assertThat(run("--source=ASCII", "--sample-users")).isEqualTo(DataLoaderCli.USAGE);
        assertThat(run("--unload-outputs")).isEqualTo(DataLoaderCli.USAGE);
        assertThat(run("--unload=/tmp/x", "--unload-outputs=yes")).isEqualTo(DataLoaderCli.USAGE);
        assertThat(run("--golden=spec.tsv", "--reference=/tmp/r")).isEqualTo(DataLoaderCli.USAGE);
        assertThat(run("--source=ASCII", "--replace", "--reference=/tmp/r", "--actual=/tmp/a"))
                .isEqualTo(DataLoaderCli.USAGE);
        assertThat(run("--unload=/tmp/x", "--unload-outputs")).as("EBCDIC has no batch output form")
                .isEqualTo(DataLoaderCli.USAGE);
        assertThat(run("--help")).isEqualTo(DataLoaderCli.OK);
        ByteArrayOutputStream text = new ByteArrayOutputStream();
        PrintStream err = new PrintStream(text, true, StandardCharsets.UTF_8);
        assertThat(DataLoaderCli.run(new String[] {"--jdbc_url=jdbc:postgresql://u:s3cret@h/db"}, k -> null, err, err))
                .isEqualTo(DataLoaderCli.USAGE);
        assertThat(text.toString(StandardCharsets.UTF_8)).contains("u:***@h").doesNotContain("s3cret");
    }

    @Test
    void secretFilePasswordsLoseOnlyTheTrailingLineEnd() {
        assertThat(DataLoaderCli.trimTrailingNewLine(" pa ss \n")).isEqualTo(" pa ss ");
        assertThat(DataLoaderCli.trimTrailingNewLine("pw\r\n")).isEqualTo("pw");
        assertThat(DataLoaderCli.trimTrailingNewLine("pw ")).isEqualTo("pw ");
    }

    @Test
    void accountAndCardNumbersAreMaskedToTheLastFourDigits() {
        assertThat(ReconciliationReport.mask("key 4111000011112222 record 2"))
                .isEqualTo("key ************2222 record 2");
        assertThat(ReconciliationReport.mask("acct 00000000001|card 1234567890")).isEqualTo("acct *******0001|card 1234567890");
        assertThat(ReconciliationReport.mask("12345678901234567890")).isEqualTo("12345678901234567890");
    }

    @Test
    void decoderErrorsWithholdFieldBytes() {
        String message = DataLoader.withholdValues(new com.carddemo.common.cobol.record.CobolDataException(
                "CUSTOMER-RECORD", "CUST-SSN", 391, "non-numeric unsigned zoned decimal '12345678X'", null));
        assertThat(message).contains("CUST-SSN at offset 391").doesNotContain("12345678");
    }

    @Test
    void decoderErrorsWithholdValuesContainingQuotes() {
        String message = DataLoader.withholdValues(new com.carddemo.common.cobol.record.CobolDataException(
                "CUSTOMER-RECORD", "CUST-SSN", 391, "non-numeric unsigned zoned decimal ''12345678'", null));
        assertThat(message).contains("CUST-SSN at offset 391").doesNotContain("12345678");
    }

    @Test
    void maskWithholdsFailingRowsAndControlCharacters() {
        java.sql.BatchUpdateException batch = new java.sql.BatchUpdateException(
                "Batch-Eintrag 0 INSERT ... ('123456789') wurde abgebrochen", "23514", new int[0]);
        batch.setNextException(new java.sql.SQLException("FEHLER: verletzt Check-Constraint\n  Detail: (1, SECRET)", "23514"));
        assertThat(DataLoader.sqlError(batch)).isEqualTo("FEHLER: verletzt Check-Constraint (SQLState 23514)");
        assertThat(DataLoader.sqlError(new java.sql.BatchUpdateException("('123456789') abgebrochen", "08006", new int[0])))
                .isEqualTo("batch insert failed (SQLState 08006)");
        assertThat(ReconciliationReport.mask("violates check constraint\n  Detail: Failing row contains (1, SECRET)."))
                .isEqualTo("violates check constraint   Detail: (failing row withheld)");
        assertThat(ReconciliationReport.mask("key A\r\nforged")).isEqualTo("key A  forged");
        assertThat(ReconciliationReport.mask("No suitable driver found for jdbc:pg://u:s3cret@h/db?password=s3cret&x=1"))
                .isEqualTo("No suitable driver found for jdbc:pg://u:***@h/db?password=***&x=1");
        assertThat(ReconciliationReport.mask("jdbc:pg://$0:s3cret@h/db")).isEqualTo("jdbc:pg://$0:***@h/db");
        assertThat(ReconciliationReport.mask("jdbc:pg://h/db?password=ab;cd&x=1")).isEqualTo("jdbc:pg://h/db?password=***&x=1");
        assertThat(ReconciliationReport.mask("Batch entry 3 INSERT INTO account.customers VALUES ('JOHN', '123456789')"
                + " was aborted: ERROR: duplicate key")).isEqualTo("Batch entry 3 (statement withheld) was aborted: ERROR: duplicate key");
        assertThat(ReconciliationReport.mask("Batch entry 0 INSERT INTO account.customers VALUES ('X was aborted', '123456789')"
                + " was aborted: ERROR: check")).isEqualTo("Batch entry 0 (statement withheld) was aborted: ERROR: check");
    }

    @Test
    void unloadOverlapCheckResolvesSymlinksBeforeDotDot(@TempDir Path dir) throws Exception {
        Path real = Files.createDirectories(dir.resolve("real/sub"));
        Files.createSymbolicLink(dir.resolve("link"), real);

        assertThat(DataLoaderCli.resolved(dir.resolve("link/../EBCDIC")))
                .isEqualTo(dir.toRealPath().resolve("real/EBCDIC"));
        assertThat(DataLoaderCli.resolved(dir.resolve("link/new/../x"))).isEqualTo(real.toRealPath().resolve("x"));
    }
}
