package com.carddemo.dataloader;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.cobol.record.CopybookParser;
import com.carddemo.common.cobol.record.DecodedRecord;
import com.carddemo.common.cobol.record.FieldLayout;
import com.carddemo.common.cobol.record.FixedLengthFile;
import com.carddemo.common.cobol.record.RecordCodec;
import com.carddemo.common.cobol.record.RecordLayout;
import com.carddemo.common.testsupport.CarddemoPaths;
import com.carddemo.common.testsupport.CarddemoPostgres;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.sql.Connection;
import java.sql.DriverManager;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.sql.Statement;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.stream.Stream;
import org.flywaydb.core.Flyway;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.springframework.security.crypto.bcrypt.BCrypt;

/** g-load: every sample dataset loads with zero rejects and reconciles against its source file. */
class DataLoaderIT {

    private static final Path DATA = CarddemoPaths.find("app/data");
    private static final Map<String, String> ENV = new HashMap<>();

    /** Records per table in the sample files (app/data/EBCDIC sizes / LRECL). */
    private static final Map<String, Integer> EBCDIC_COUNTS = Map.of(
            "account.accounts", 50, "account.customers", 50, "account.card_xref", 50, "card.cards", 50,
            "transaction.tran_cat_balances", 50, "transaction.disclosure_groups", 51,
            "transaction.tran_types", 7, "transaction.tran_categories", 18, "auth.users", 10,
            "transaction.transactions", 0);

    record Result(int exitCode, String out, String err) {
    }

    @BeforeAll
    static void migrateServiceSchemas() {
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

    static Result load(String... args) {
        ByteArrayOutputStream out = new ByteArrayOutputStream();
        ByteArrayOutputStream err = new ByteArrayOutputStream();
        int code = DataLoaderCli.run(args, ENV::get, new PrintStream(out, true, StandardCharsets.UTF_8),
                new PrintStream(err, true, StandardCharsets.UTF_8));
        Result result = new Result(code, out.toString(StandardCharsets.UTF_8), err.toString(StandardCharsets.UTF_8));
        System.out.print(result.out());
        System.out.print(result.err());
        return result;
    }

    @Test
    void everyEbcdicDatasetLoadsWithZeroRejectsAndReconciles() throws Exception {
        Result result = load("--source=EBCDIC", "--replace", "--sample-users", "--data-dir=" + DATA);

        assertThat(result.exitCode()).as(result.err()).isZero();
        assertThat(result.out()).contains("g-load OK: 13 datasets").doesNotContain("MISMATCH");
        for (String file : List.of("ACCTDATA.PS", "ACCDATA.PS", "CUSTDATA.PS", "CARDDATA.PS", "CARDXREF.PS",
                "TRANTYPE.PS", "TRANCATG.PS", "DISCGRP.PS", "TCATBALF.PS", "DALYTRAN.PS.INIT", "USRSEC.PS",
                "DALYTRAN.PS", "EXPORT.DATA.PS")) {
            assertThat(result.out()).contains("EBCDIC/AWS.M2.CARDDEMO." + file + " ");
        }
        assertThat(rowCounts()).containsAllEntriesOf(EBCDIC_COUNTS);
        assertThat(stagedCount()).isEqualTo(300);
        assertThat(workCount("EXPORT.DATA")).isEqualTo(500);
        assertThat(result.out()).contains("EXP-CARD-CVV-CD zeroed in 50 records");
    }

    @Test
    void storedExportCardRecordsHoldNoCvv() throws Exception {
        assertThat(load("--source=EBCDIC", "--replace", "--data-dir=" + DATA).exitCode()).isZero();
        RecordLayout layout = CopybookParser.parse(
                Files.readString(DATA.resolveSibling("cpy/CVEXPORT.cpy"), StandardCharsets.ISO_8859_1), "EXPORT-RECORD");
        FieldLayout cvv = layout.field("EXP-CARD-CVV-CD", java.util.Set.of("EXPORT-CARD-DATA"));
        FieldLayout type = layout.field("EXPORT-REC-TYPE", java.util.Set.of());
        int cards = 0;
        try (Connection c = connect("batch"); Statement s = c.createStatement();
             ResultSet rs = s.executeQuery("SELECT record FROM batch.work_dataset_record WHERE dataset = 'EXPORT.DATA'")) {
            while (rs.next()) {
                byte[] record = rs.getBytes(1);
                if (record[type.offset()] == (byte) 0xC4) {
                    cards++;
                    for (int b = cvv.offset(); b < cvv.offset() + cvv.length(); b++) {
                        assertThat(record[b]).isZero();
                    }
                }
            }
        }
        assertThat(cards).isEqualTo(50);
    }

    @Test
    void everyAsciiDatasetLoadsWithZeroRejectsAndReconciles() throws Exception {
        Result result = load("--source=ASCII", "--replace", "--data-dir=" + DATA);

        assertThat(result.exitCode()).as(result.err()).isZero();
        assertThat(result.out()).contains("g-load OK: 9 datasets").doesNotContain("MISMATCH");
        Map<String, Integer> counts = rowCounts();
        EBCDIC_COUNTS.forEach((table, count) -> {
            if (!table.equals("auth.users")) {
                assertThat(counts).containsEntry(table, count);
            }
        });
    }

    @Test
    void usrsecPasswordsAreStoredOnlyAsCaseFoldedBcryptHashes() throws Exception {
        assertThat(load("--source=EBCDIC", "--replace", "--sample-users", "--data-dir=" + DATA).exitCode()).isZero();

        RecordCodec codec = RecordCodec.of(CopybookParser.parse(
                Files.readString(DATA.resolveSibling("cpy/CSUSR01Y.cpy"), StandardCharsets.ISO_8859_1),
                "SEC-USER-DATA"), CodePage.EBCDIC);
        Map<String, String> clearText = new HashMap<>();
        for (byte[] record : FixedLengthFile.split(Files.readAllBytes(DATA.resolve("EBCDIC/AWS.M2.CARDDEMO.USRSEC.PS")), 80)) {
            DecodedRecord user = codec.decode(record);
            clearText.put(user.getString("SEC-USR-ID").stripTrailing(), user.getString("SEC-USR-PWD").stripTrailing());
        }
        try (Connection c = connect("auth"); Statement s = c.createStatement();
             ResultSet rs = s.executeQuery("SELECT usr_id, password_hash, password_case_folded FROM auth.users")) {
            int users = 0;
            while (rs.next()) {
                users++;
                String password = clearText.get(rs.getString(1));
                String hash = rs.getString(2);
                assertThat(hash).startsWith("$2a$12$").isNotEqualTo(password).doesNotContain(password);
                assertThat(BCrypt.checkpw(password.toUpperCase(Locale.ROOT), hash)).isTrue();
                assertThat(rs.getBoolean(3)).isTrue();
            }
            assertThat(users).isEqualTo(clearText.size());
        }
    }

    @Test
    void eachStagingOfDalytranIsANewInstanceWithItsLoadTimeAndCodePage() throws Exception {
        assertThat(load("--source=EBCDIC", "--replace", "--data-dir=" + DATA).exitCode()).isZero();
        assertThat(load("--source=ASCII", "--dataset=DALYTRAN.PS", "--data-dir=" + DATA).exitCode()).as("day 2")
                .isZero();

        List<String> stagings = new ArrayList<>();
        try (Connection c = connect("batch"); Statement s = c.createStatement();
             ResultSet rs = s.executeQuery("SELECT r.code_page, count(i.record_seq), bool_and(r.loaded_at IS NOT NULL),"
                     + " bool_and(r.posted_at IS NULL) FROM batch.dalytran_staging r JOIN batch.dalytran_input i"
                     + " USING (job_instance_id) GROUP BY r.job_instance_id, r.code_page ORDER BY r.job_instance_id")) {
            while (rs.next()) {
                stagings.add(rs.getString(1) + " " + rs.getInt(2) + " " + rs.getBoolean(3) + " " + rs.getBoolean(4));
            }
        }
        assertThat(stagings).containsExactly("EBCDIC 300 true true", "ASCII 300 true true");
        assertThat(rowCounts().get("account.accounts")).as("--dataset loads nothing else").isEqualTo(50);

        assertThat(load("--source=EBCDIC", "--replace", "--data-dir=" + DATA).exitCode()).isZero();
        assertThat(stagedCount()).as("--replace clears every staging").isEqualTo(300);
        for (String refused : List.of("--dataset=NOPE", "--dataset=,", "--dataset=TRANTYPE.PS", "--dataset=USRSEC.PS")) {
            assertThat(load("--source=ASCII", refused, "--data-dir=" + DATA).exitCode()).as(refused).isEqualTo(16);
        }
        assertThat(load("--source=ASCII", "--replace", "--dataset=DALYTRAN.PS", "--data-dir=" + DATA).exitCode())
                .as("--dataset with --replace").isEqualTo(16);
        assertThat(stagedCount()).isEqualTo(300);
    }

    @Test
    void replaceClearsChildrenFirstAndReloadsIdempotently() throws Exception {
        assertThat(load("--source=EBCDIC", "--replace", "--sample-users", "--data-dir=" + DATA).exitCode()).isZero();
        Map<String, Integer> first = rowCounts();
        assertThat(load("--source=EBCDIC", "--replace", "--sample-users", "--data-dir=" + DATA).exitCode()).isZero();

        assertThat(rowCounts()).isEqualTo(first);
        assertThat(stagedCount()).isEqualTo(300);
        assertThat(workCount("DALYTRAN.PS")).isZero();
        try (Connection c = connect("card"); Statement s = c.createStatement();
             ResultSet rs = s.executeQuery("SELECT min(insert_seq), max(insert_seq) FROM card.cards")) {
            rs.next();
            assertThat(rs.getLong(1)).isEqualTo(1);
            assertThat(rs.getLong(2)).isEqualTo(50);
        }
    }

    @Test
    void asciiReplaceAlsoClearsPostedTransactions() throws Exception {
        assertThat(load("--source=ASCII", "--replace", "--data-dir=" + DATA).exitCode()).isZero();
        try (Connection c = connect("transaction"); Statement s = c.createStatement()) {
            s.executeUpdate("INSERT INTO transaction.transactions (tran_id, cat_cd, amt, merchant_id, orig_ts, proc_ts) "
                    + "VALUES ('0000000000000001', 1, 1.00, 1, '', '')");
        }

        assertThat(load("--source=ASCII", "--replace", "--data-dir=" + DATA).exitCode()).isZero();

        assertThat(rowCounts()).containsEntry("transaction.transactions", 0);
    }

    /** s4.3: a reload must not leave POSTTRAN's TRAN-ID ledgers to replay stale postings on the next run. */
    @Test
    void replaceAlsoClearsThePostingLedgers() throws Exception {
        assertThat(load("--source=ASCII", "--replace", "--data-dir=" + DATA).exitCode()).isZero();
        try (Connection c = connect("account"); Statement s = c.createStatement()) {
            s.executeUpdate("INSERT INTO account.account_postings (tran_id, acct_id, amt, curr_bal_before,"
                    + " curr_bal_after, curr_cyc_credit_after, curr_cyc_debit_after)"
                    + " VALUES ('0000000000000001', 1, 1.00, 0, 1.00, 1.00, 0)");
        }
        try (Connection c = connect("transaction"); Statement s = c.createStatement()) {
            s.executeUpdate("INSERT INTO transaction.posting_outbox (tran_id, acct_id, type_cd, cat_cd, amt,"
                    + " content_sha256, tcatbal_created, tcatbal_before, tcatbal_after, event_type, payload)"
                    + " VALUES ('0000000000000001', 1, '01', 1, 1.00, repeat('0', 64), true, 0, 1.00,"
                    + " 'TransactionPosted', '{}')");
        }

        assertThat(load("--source=ASCII", "--replace", "--data-dir=" + DATA).exitCode()).isZero();

        for (String ledger : List.of("account.account_postings", "transaction.posting_outbox")) {
            try (Connection c = connect(ledger.substring(0, ledger.indexOf('.'))); Statement s = c.createStatement();
                 ResultSet rs = s.executeQuery("SELECT count(*) FROM " + ledger)) {
                rs.next();
                assertThat(rs.getInt(1)).as(ledger).isZero();
            }
        }
    }

    @Test
    void replaceClearsAppliedInterestCyclesWithTheBalances() throws Exception {
        assertThat(load("--source=ASCII", "--replace", "--data-dir=" + DATA).exitCode()).isZero();
        try (Connection c = connect("account"); Statement s = c.createStatement()) {
            s.executeUpdate("INSERT INTO account.interest_cycles (acct_id, cycle_month, parm_date, total_interest, "
                    + "curr_bal_before, curr_bal_after) VALUES (1, '202207', '2022071800', 1.00, 0.00, 1.00)");
        }

        assertThat(load("--source=ASCII", "--replace", "--data-dir=" + DATA).exitCode()).isZero();

        assertThat(rowCounts()).containsEntry("account.interest_cycles", 0).containsEntry("account.accounts", 50);
    }

    @Test
    void withoutReplaceANonEmptyTargetStopsTheLoad() {
        assertThat(load("--source=EBCDIC", "--replace", "--data-dir=" + DATA).exitCode()).isZero();

        Result again = load("--source=EBCDIC", "--data-dir=" + DATA);

        assertThat(again.exitCode()).isEqualTo(DataLoaderCli.LOAD_FAILED);
        assertThat(again.err()).contains("is not empty").contains("--replace");
    }

    @Test
    void aRecordThatFailsToDecodeStopsTheLoadNamingDatasetAndRecordNumber(@TempDir Path tmp) throws Exception {
        assertThat(load("--source=ASCII", "--replace", "--data-dir=" + DATA).exitCode()).isZero();
        Path data = copyOfAsciiData(tmp);
        replaceInLine(data.resolve("ASCII/acctdata.txt"), 3, 5, "X");

        Result result = load("--source=ASCII", "--replace", "--data-dir=" + data);

        assertThat(result.exitCode()).isEqualTo(DataLoaderCli.LOAD_FAILED);
        assertThat(result.err()).contains("nothing committed").contains("AWS.M2.CARDDEMO.ACCTDATA.PS record 3")
                .contains("ACCT-ID");
        assertThat(rowCounts()).containsEntry("account.accounts", 50).containsEntry("card.cards", 50);
    }

    @Test
    void anInvalidCardExpiryDateStopsTheLoadNamingKeyAndField(@TempDir Path tmp) throws Exception {
        Path data = copyOfAsciiData(tmp);
        Path cards = data.resolve("ASCII/carddata.txt");
        String cardNum = Files.readAllLines(cards, StandardCharsets.ISO_8859_1).get(1).substring(0, 16);
        replaceInLine(cards, 2, 80, "2025-02-30");

        Result result = load("--source=ASCII", "--replace", "--data-dir=" + data);

        assertThat(result.exitCode()).isEqualTo(DataLoaderCli.LOAD_FAILED);
        assertThat(result.err()).contains("AWS.M2.CARDDEMO.CARDDATA.PS record 2")
                .contains("key ************" + cardNum.substring(12)).doesNotContain(cardNum).contains("CARD-EXPIRAION-DATE").doesNotContain("2025-02-30");
    }

    @Test
    void cvvIsNotStored() throws Exception {
        try (Connection c = connect("card"); Statement s = c.createStatement();
             ResultSet rs = s.executeQuery("SELECT count(*) FROM information_schema.columns "
                     + "WHERE table_schema = 'card' AND column_name LIKE '%cvv%'")) {
            rs.next();
            assertThat(rs.getInt(1)).isZero();
        }
        assertThat(Datasets.CARDS.columns()).noneMatch(c -> c.field().equals("CARD-CVV-CD"));
    }

    private static Path copyOfAsciiData(Path tmp) throws IOException {
        Path data = tmp.resolve("app/data");
        Files.createDirectories(data.resolve("ASCII"));
        Files.createDirectories(tmp.resolve("app/cpy"));
        try (Stream<Path> files = Files.list(DATA.resolve("ASCII"))) {
            for (Path f : files.toList()) {
                Files.copy(f, data.resolve("ASCII").resolve(f.getFileName()));
            }
        }
        try (Stream<Path> files = Files.list(DATA.resolveSibling("cpy"))) {
            for (Path f : files.toList()) {
                Files.copy(f, tmp.resolve("app/cpy").resolve(f.getFileName()));
            }
        }
        return data;
    }

    private static void replaceInLine(Path file, int lineNumber, int offset, String text) throws IOException {
        byte[] bytes = Files.readAllBytes(file);
        int line = 1;
        int start = 0;
        while (line < lineNumber) {
            if (bytes[start++] == '\n') {
                line++;
            }
        }
        byte[] replacement = text.getBytes(StandardCharsets.ISO_8859_1);
        System.arraycopy(replacement, 0, bytes, start + offset, replacement.length);
        Files.write(file, bytes);
    }

    private static Map<String, Integer> rowCounts() throws SQLException {
        Map<String, Integer> counts = new HashMap<>();
        for (Dataset.Table table : DataLoader.CLEAR_ORDER) {
            try (Connection c = connect(table.schema()); Statement s = c.createStatement();
                 ResultSet rs = s.executeQuery("SELECT count(*) FROM " + table.qualified())) {
                rs.next();
                counts.put(table.qualified(), rs.getInt(1));
            }
        }
        return counts;
    }

    private static int workCount(String dataset) throws SQLException {
        try (Connection c = connect("batch"); Statement s = c.createStatement();
             ResultSet rs = s.executeQuery("SELECT count(*) FROM batch.work_dataset_record WHERE dataset = '"
                     + dataset + "'")) {
            rs.next();
            return rs.getInt(1);
        }
    }

    private static int stagedCount() throws SQLException {
        try (Connection c = connect("batch"); Statement s = c.createStatement();
             ResultSet rs = s.executeQuery("SELECT count(*) FROM batch.dalytran_input i JOIN batch.batch_job_instance j"
                     + " USING (job_instance_id) WHERE j.job_name = 'POSTTRAN' AND j.job_key LIKE 'data-loader:DALYTRAN:%'")) {
            rs.next();
            return rs.getInt(1);
        }
    }

    static Connection connect(String schema) throws SQLException {
        return DriverManager.getConnection(ENV.get("CARDDEMO_DB_URL"), CarddemoPostgres.username(schema),
                CarddemoPostgres.password(schema));
    }
}
