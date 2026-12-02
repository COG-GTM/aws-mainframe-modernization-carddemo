package com.carddemo.batch.cbimport;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.batch.BatchServiceApplication;
import com.carddemo.batch.cbexport.ExportRecords;
import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.batch.framework.BatchJobRunner;
import com.carddemo.batch.framework.BatchRunResult;
import com.carddemo.batch.framework.RecordFormat;
import com.carddemo.batch.utility.SystemOfRecord;
import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.testsupport.CarddemoPaths;
import com.carddemo.common.testsupport.CarddemoPostgres;
import com.carddemo.dataloader.Dataset;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
import java.util.UUID;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.DefaultApplicationArguments;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.boot.test.context.TestConfiguration;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Import;
import org.springframework.context.annotation.Primary;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;

/**
 * CBEXPORT then CBIMPORT with {@code CODEPAGE=EBCDIC} (a z/OS branch export, cp037) loads the same table rows as the
 * ASCII round trip. The owning services' bulk loads are stood in for by {@link Tables}.
 */
@SpringBootTest(classes = BatchServiceApplication.class, webEnvironment = SpringBootTest.WebEnvironment.NONE)
@Import(BranchMigrationCodePageIT.StandIn.class)
class BranchMigrationCodePageIT {

    private static final Path DATASETS;

    static {
        try {
            DATASETS = Files.createTempDirectory("carddemo-branch-migration");
        } catch (IOException e) {
            throw new ExceptionInInitializerError(e);
        }
    }

    @DynamicPropertySource
    static void properties(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "batch");
        registry.add("carddemo.batch.datasets-root", DATASETS::toString);
    }

    /** Each table's loaded records, as text so whole tables compare by value. */
    static final class Tables implements SystemOfRecord {
        final Map<String, List<String>> rows = new TreeMap<>();

        @Override
        public Result load(Dataset.Table table, List<byte[]> records) {
            List<String> loaded = rows.computeIfAbsent(table.qualified(), t -> new ArrayList<>());
            records.forEach(r -> loaded.add(new String(r, StandardCharsets.ISO_8859_1)));
            return new Result(records.size(), List.of());
        }

        @Override
        public List<byte[]> unload(Dataset.Table table) {
            throw new UnsupportedOperationException();
        }

        @Override
        public int delete(Dataset.Table table, List<byte[]> records) {
            throw new UnsupportedOperationException();
        }

        @Override
        public int truncate(Dataset.Table table) {
            throw new UnsupportedOperationException();
        }
    }

    @TestConfiguration
    static class StandIn {
        @Bean
        @Primary
        Tables tables() {
            return new Tables();
        }
    }

    @Autowired
    BatchJobRunner runner;

    @Autowired
    Tables tables;

    BatchRunResult run(String job, List<String> args) {
        List<String> all = new ArrayList<>(args);
        all.add(0, "--job=" + job);
        all.add("--param=RUN=" + UUID.randomUUID());
        return runner.run(BatchCommandLine.parse(new DefaultApplicationArguments(all.toArray(String[]::new))));
    }

    Path export(String codePage) {
        Path expfile = DATASETS.resolve("export-" + codePage);
        BatchRunResult result = run("CBEXPORT", List.of(
                "--dd=CUSTFILE=" + CarddemoPaths.find("app/data/ASCII/custdata.txt"),
                "--dd=ACCTFILE=" + CarddemoPaths.find("app/data/ASCII/acctdata.txt"),
                "--dd=XREFFILE=" + CarddemoPaths.find("app/data/ASCII/cardxref.txt"),
                "--dd=TRANSACT=" + CarddemoPaths.find("app/data/ASCII/dailytran.txt"),
                "--dd=CARDFILE=" + CarddemoPaths.find("app/data/ASCII/carddata.txt"),
                "--dd=EXPFILE=" + expfile, "--param=CURRENT-DATE=2022-07-18T00:00:00",
                "--param=CODEPAGE=" + codePage));
        assertThat(result.returnCode()).isZero();
        return expfile;
    }

    Map<String, List<String>> importTables(Path expfile, String codePage) throws IOException {
        tables.rows.clear();
        Path out = Files.createDirectories(DATASETS.resolve("import-" + codePage));
        List<String> args = new ArrayList<>(List.of("--dd=EXPFILE=" + expfile, "--param=CODEPAGE=" + codePage));
        for (String dd : CbImportJobConfiguration.OUTPUTS) {
            args.add("--dd=" + dd + "=" + out.resolve(dd));
        }
        assertThat(run("CBIMPORT", args).returnCode()).isZero();
        assertThat(Files.size(out.resolve("ERROUT"))).as("no record type misread").isZero();
        return new TreeMap<>(tables.rows);
    }

    @Test
    void ebcdicExportImportsTheSameRowsAsAscii() throws IOException {
        byte[] ascii = Files.readAllBytes(export("ASCII"));
        byte[] ebcdic = Files.readAllBytes(export("EBCDIC"));

        List<byte[]> asciiRecords = RecordFormat.FB.read(ascii, ExportRecords.LENGTH);
        List<byte[]> ebcdicRecords = RecordFormat.FB.read(ebcdic, ExportRecords.LENGTH);
        assertThat(ebcdicRecords).hasSameSizeAs(asciiRecords);
        assertThat(ebcdic[0]).as("EXPORT-REC-TYPE 'C' in cp037").isEqualTo((byte) 0xC3);
        for (int i = 0; i < asciiRecords.size(); i++) {
            assertThat(ebcdicRecords.get(i))
                    .isEqualTo(ExportRecords.recode(asciiRecords.get(i), CodePage.ASCII, CodePage.EBCDIC));
        }

        Map<String, List<String>> fromAscii = importTables(DATASETS.resolve("export-ASCII"), "ASCII");
        Map<String, List<String>> fromEbcdic = importTables(DATASETS.resolve("export-EBCDIC"), "EBCDIC");

        assertThat(fromAscii).hasSize(5);
        assertThat(fromEbcdic).isEqualTo(fromAscii);
    }

    @Test
    void anUnknownCodePageIsRejectedBeforeAnythingRuns() throws IOException {
        Path out = Files.createDirectories(DATASETS.resolve("import-UTF8"));
        Path expfile = Files.write(out.resolve("EXPFILE"), new byte[0]);
        List<String> args = new ArrayList<>(List.of("--dd=EXPFILE=" + expfile, "--param=CODEPAGE=UTF8"));
        for (String dd : CbImportJobConfiguration.OUTPUTS) {
            args.add("--dd=" + dd + "=" + out.resolve(dd));
        }
        assertThat(run("CBIMPORT", args).returnCode()).isEqualTo(16);
        assertThat(out.resolve("CUSTOUT")).doesNotExist();
    }
}
