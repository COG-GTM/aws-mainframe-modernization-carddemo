package com.carddemo.dataloader;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.cobol.record.CopybookParser;
import com.carddemo.common.cobol.record.FieldLayout;
import com.carddemo.common.cobol.record.FixedLengthFile;
import com.carddemo.common.cobol.record.LineSequentialFile;
import com.carddemo.common.cobol.record.RecordCodec;
import com.carddemo.common.cobol.record.RecordLayout;
import com.carddemo.common.testsupport.CarddemoPaths;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.sql.Connection;
import java.sql.Statement;
import java.util.Arrays;
import java.util.List;
import java.util.Set;
import java.util.stream.Stream;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

/** g-roundtrip: load then unload reproduces every sample dataset byte for byte, outside the reviewed exceptions. */
class DataUnloaderIT {

    private static final Path DATA = CarddemoPaths.find("app/data");
    private static final List<String> EBCDIC_FILES = List.of("ACCTDATA.PS", "ACCDATA.PS", "CUSTDATA.PS",
            "CARDDATA.PS", "CARDXREF.PS", "TRANTYPE.PS", "TRANCATG.PS", "DISCGRP.PS", "TCATBALF.PS",
            "DALYTRAN.PS.INIT", "USRSEC.PS", "DALYTRAN.PS", "EXPORT.DATA.PS");

    @BeforeAll
    static void migrate() {
        DataLoaderIT.migrateServiceSchemas();
    }

    @Test
    void ebcdicLoadThenUnloadIsByteIdenticalOutsideTheReviewedExceptions(@TempDir Path out) throws IOException {
        assertThat(DataLoaderIT.load("--source=EBCDIC", "--replace", "--sample-users", "--data-dir=" + DATA).exitCode())
                .isZero();

        DataLoaderIT.Result result = DataLoaderIT.load("--source=EBCDIC", "--sample-users", "--data-dir=" + DATA,
                "--unload=" + out);

        assertThat(result.exitCode()).as(result.out() + result.err()).isZero();
        assertThat(result.out()).contains("g-roundtrip OK: 13 datasets").doesNotContain("MISMATCH")
                .contains("CARD-CVV-CD (50 records)").contains("EXP-CARD-CVV-CD (50 records)")
                .contains("SEC-USR-PWD (10 records)");
        for (String file : EBCDIC_FILES) {
            Path unloaded = out.resolve("EBCDIC/AWS.M2.CARDDEMO." + file);
            Path source = DATA.resolve("EBCDIC/AWS.M2.CARDDEMO." + file);
            if (Set.of("CARDDATA.PS", "EXPORT.DATA.PS", "USRSEC.PS").contains(file)) {
                assertThat(Files.size(unloaded)).as(file).isEqualTo(Files.size(source));
            } else {
                assertThat(Files.readAllBytes(unloaded)).as(file).isEqualTo(Files.readAllBytes(source));
            }
        }
        assertThat(onlyCvvDiffers("EBCDIC/AWS.M2.CARDDEMO.CARDDATA.PS", CodePage.EBCDIC, out)).isEqualTo(50);
    }

    @Test
    void asciiLoadThenUnloadIsByteIdenticalOutsideTheReviewedExceptions(@TempDir Path out) throws IOException {
        assertThat(DataLoaderIT.load("--source=ASCII", "--replace", "--data-dir=" + DATA).exitCode()).isZero();

        DataLoaderIT.Result result = DataLoaderIT.load("--source=ASCII", "--data-dir=" + DATA, "--unload=" + out);

        assertThat(result.exitCode()).as(result.out() + result.err()).isZero();
        assertThat(result.out()).contains("g-roundtrip OK: 9 datasets").doesNotContain("MISMATCH")
                .contains("CARD-CVV-CD (50 records)");
        try (Stream<Path> files = Files.list(DATA.resolve("ASCII"))) {
            for (Path source : files.toList()) {
                Path unloaded = out.resolve("ASCII").resolve(source.getFileName());
                if (source.getFileName().toString().equals("carddata.txt")) {
                    assertThat(Files.size(unloaded)).isEqualTo(Files.size(source));
                } else {
                    assertThat(Files.readAllBytes(unloaded)).as(source.toString()).isEqualTo(Files.readAllBytes(source));
                }
            }
        }
    }

    /** s4.2: TRANSACT has no sample file; --unload-outputs writes it as GnuCOBOL does, one 350-byte line per row. */
    @Test
    void transactUnloadsInKeyOrderAsAsciiLineSequential(@TempDir Path out) throws Exception {
        assertThat(DataLoaderIT.load("--source=ASCII", "--replace", "--data-dir=" + DATA).exitCode()).isZero();
        try (Connection c = DataLoaderIT.connect("transaction"); Statement s = c.createStatement()) {
            s.executeUpdate("INSERT INTO transaction.transactions (tran_id, type_cd, cat_cd, source, description, amt,"
                    + " merchant_id, merchant_name, merchant_city, merchant_zip, card_num, orig_ts, proc_ts) VALUES"
                    + " ('0000000000000002', '01', 1, 'POS TERM', 'Purchase', -12.34, 800000000, 'Shop', 'Town',"
                    + " '00000', '0000000000000000', '2022-07-18 10:00:00.000000', '2022-07-18 10:00:01.000000'),"
                    + " ('0000000000000001', '02', 2, 'OPERATOR', 'Return', 5.00, 1, 'Store', 'City', '11111',"
                    + " '1111111111111111', '2022-07-17 09:00:00.000000', '2022-07-17 09:00:01.000000')");
        }

        DataLoaderIT.Result result = DataLoaderIT.load("--source=ASCII", "--data-dir=" + DATA, "--unload=" + out,
                "--unload-outputs");

        assertThat(result.exitCode()).as(result.out() + result.err()).isZero();
        assertThat(result.out()).contains("unloaded AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS: 2 records");
        RecordCodec codec = codec("CVTRA05Y", "TRAN-RECORD", CodePage.ASCII);
        byte[] bytes = Files.readAllBytes(out.resolve("ASCII/transact.txt"));
        assertThat(bytes).hasSize(2 * 351);
        List<com.carddemo.common.cobol.record.LineSequentialFile.Line> lines =
                com.carddemo.common.cobol.record.LineSequentialFile.read(bytes, 350);
        assertThat(lines).extracting(l -> codec.decode(l.record()).getString("TRAN-ID"))
                .containsExactly("0000000000000001", "0000000000000002");
        assertThat(codec.decode(lines.get(1).record()).getDecimal("TRAN-AMT")).isEqualByComparingTo("-12.34");
        assertThat(new String(lines.get(1).record(), 140, 3, StandardCharsets.ISO_8859_1)).isEqualTo("23M");
        // s4.3: POSTTRAN posts ACCTDATA and TCATBALF through the services; their outputs are full-LRECL lines too
        assertThat(result.out()).contains("unloaded AWS.M2.CARDDEMO.ACCTDATA.VSAM.KSDS",
                "unloaded AWS.M2.CARDDEMO.TCATBALF.VSAM.KSDS");
        assertThat(LineSequentialFile.read(Files.readAllBytes(out.resolve("ASCII/acctdata.txt")), 300))
                .isNotEmpty().allSatisfy(l -> assertThat(l.physicalLength()).isEqualTo(300));
        assertThat(LineSequentialFile.read(Files.readAllBytes(out.resolve("ASCII/tcatbal.txt")), 50))
                .isNotEmpty().allSatisfy(l -> assertThat(l.physicalLength()).isEqualTo(50));
    }

    /** NULLs loaded from LOW-VALUES, zero dates and blanks, and a negative zero, unload as the bytes they came from. */
    @Test
    void nullAndZeroSourceFormsUnloadAsTheOriginalBytes(@TempDir Path dir) throws IOException {
        Path data = copyOfSampleData(dir);
        Path acct = data.resolve("EBCDIC/AWS.M2.CARDDEMO.ACCTDATA.PS");
        RecordCodec accounts = codec("CVACT01Y", "ACCOUNT-RECORD", CodePage.EBCDIC);
        List<byte[]> records = FixedLengthFile.split(Files.readAllBytes(acct), 300);
        fill(records.get(0), accounts.layout(), "ACCT-REISSUE-DATE", (byte) 0x00);
        put(records.get(1), accounts.layout(), "ACCT-REISSUE-DATE", "0000-00-00", CodePage.EBCDIC);
        put(records.get(2), accounts.layout(), "ACCT-REISSUE-DATE", "0000000000", CodePage.EBCDIC);
        fill(records.get(3), accounts.layout(), "ACCT-GROUP-ID", (byte) 0x00);
        fill(records.get(4), accounts.layout(), "ACCT-GROUP-ID", CodePage.EBCDIC.space());
        put(records.get(5), accounts.layout(), "ACCT-CURR-CYC-DEBIT", "00000000000}", CodePage.EBCDIC);
        put(records.get(6), accounts.layout(), "FILLER", "x".repeat(178), CodePage.EBCDIC);
        put(records.get(7), accounts.layout(), "ACCT-CURR-CYC-CREDIT", "000000012345", CodePage.EBCDIC);
        Files.write(acct, FixedLengthFile.join(records));
        put(records.get(8), accounts.layout(), "FILLER", "y".repeat(178), CodePage.EBCDIC);
        Files.write(data.resolve("EBCDIC/AWS.M2.CARDDEMO.ACCDATA.PS"), FixedLengthFile.join(records));
        Path trantype = data.resolve("EBCDIC/AWS.M2.CARDDEMO.TRANTYPE.PS");
        RecordCodec types = codec("CVTRA03Y", "TRAN-TYPE-RECORD", CodePage.EBCDIC);
        List<byte[]> typeRecords = FixedLengthFile.split(Files.readAllBytes(trantype), 60);
        put(typeRecords.get(0), types.layout(), "TRAN-TYPE-DESC", String.format("%-50s", "Purchase\t"),
                CodePage.EBCDIC);
        Files.write(trantype, FixedLengthFile.join(typeRecords));
        Path ascii = data.resolve("ASCII/acctdata.txt");
        String text = Files.readString(ascii, StandardCharsets.ISO_8859_1);
        Files.writeString(ascii, text.substring(0, 68) + "\0".repeat(10) + text.substring(78),
                StandardCharsets.ISO_8859_1);

        for (String format : List.of("EBCDIC", "ASCII")) {
            assertThat(DataLoaderIT.load("--source=" + format, "--replace", "--data-dir=" + data).exitCode()).isZero();
            Path out = dir.resolve("out-" + format);
            DataLoaderIT.Result result = DataLoaderIT.load("--source=" + format, "--data-dir=" + data, "--unload=" + out);

            assertThat(result.exitCode()).as(result.out()).isZero();
            String file = format.equals("EBCDIC") ? "EBCDIC/AWS.M2.CARDDEMO.ACCTDATA.PS" : "ASCII/acctdata.txt";
            assertThat(Files.readAllBytes(out.resolve(file))).isEqualTo(Files.readAllBytes(data.resolve(file)));
        }
    }

    /** A source form that only matches the loaded value is dropped once the value changes. */
    @Test
    void aChangedAmountUnloadsCanonicallyNotAsItsLoadedForm(@TempDir Path dir) throws Exception {
        Path data = copyOfSampleData(dir);
        Path acct = data.resolve("EBCDIC/AWS.M2.CARDDEMO.ACCTDATA.PS");
        RecordCodec accounts = codec("CVACT01Y", "ACCOUNT-RECORD", CodePage.EBCDIC);
        List<byte[]> records = FixedLengthFile.split(Files.readAllBytes(acct), 300);
        put(records.get(0), accounts.layout(), "ACCT-CURR-CYC-CREDIT", "000000012345", CodePage.EBCDIC);
        Files.write(acct, FixedLengthFile.join(records));
        Files.write(data.resolve("EBCDIC/AWS.M2.CARDDEMO.ACCDATA.PS"), FixedLengthFile.join(records));
        long acctId = accounts.decode(records.get(0)).getLong("ACCT-ID");
        assertThat(DataLoaderIT.load("--source=EBCDIC", "--replace", "--data-dir=" + data).exitCode()).isZero();
        try (Connection c = DataLoaderIT.connect("account"); Statement s = c.createStatement()) {
            s.execute("UPDATE account.accounts SET curr_cyc_credit = 0 WHERE acct_id = " + acctId);
        }

        DataLoaderIT.Result result = DataLoaderIT.load("--source=EBCDIC", "--data-dir=" + data,
                "--unload=" + dir.resolve("out"));

        assertThat(result.exitCode()).as(result.out()).isEqualTo(DataLoaderCli.MISMATCH);
        assertThat(result.out()).contains("ACCTDATA");

        byte[] unloaded = FixedLengthFile.split(
                Files.readAllBytes(dir.resolve("out/EBCDIC/AWS.M2.CARDDEMO.ACCTDATA.PS")), 300).get(0);
        assertThat(accounts.decode(unloaded).getDecimal("ACCT-CURR-CYC-CREDIT")).isEqualByComparingTo("0");
    }

    /** EBCDIC sorts letters before digits: the KSDS order of USRSEC keys survives a COLLATE "C" table. */
    @Test
    void ebcdicRecordsUnloadInEbcdicKeyOrder(@TempDir Path dir) throws IOException {
        Path data = copyOfSampleData(dir);
        Path usrsec = data.resolve("EBCDIC/AWS.M2.CARDDEMO.USRSEC.PS");
        RecordCodec users = codec("CSUSR01Y", "SEC-USER-DATA", CodePage.EBCDIC);
        List<byte[]> records = FixedLengthFile.split(Files.readAllBytes(usrsec), 80);
        put(records.get(0), users.layout(), "SEC-USR-ID", "AAAAAAAA", CodePage.EBCDIC);
        put(records.get(1), users.layout(), "SEC-USR-ID", "AAAAAAA1", CodePage.EBCDIC);
        Files.write(usrsec, FixedLengthFile.join(records));
        assertThat(DataLoaderIT.load("--source=EBCDIC", "--replace", "--sample-users", "--data-dir=" + data)
                .exitCode()).isZero();

        DataLoaderIT.Result result = DataLoaderIT.load("--source=EBCDIC", "--sample-users", "--data-dir=" + data,
                "--unload=" + dir.resolve("out"));

        assertThat(result.exitCode()).as(result.out()).isZero();
        List<byte[]> unloaded = FixedLengthFile.split(
                Files.readAllBytes(dir.resolve("out/EBCDIC/AWS.M2.CARDDEMO.USRSEC.PS")), 80);
        assertThat(users.decode(unloaded.get(0)).getString("SEC-USR-ID")).isEqualTo("AAAAAAAA");
        assertThat(users.decode(unloaded.get(1)).getString("SEC-USR-ID")).isEqualTo("AAAAAAA1");
    }

    /** Once TRANSACT holds rows, its unload is those rows in key order instead of the TRANFILE placeholder. */
    @Test
    void transactionsUnloadAsTranRecordsOnceTheTableHoldsRows(@TempDir Path out) throws Exception {
        assertThat(DataLoaderIT.load("--source=EBCDIC", "--replace", "--data-dir=" + DATA).exitCode()).isZero();
        try (Connection c = DataLoaderIT.connect("transaction"); Statement s = c.createStatement()) {
            s.execute("INSERT INTO transaction.transactions (tran_id, type_cd, cat_cd, source, description, amt,"
                    + " merchant_id, merchant_name, merchant_city, merchant_zip, card_num, orig_ts, proc_ts) VALUES"
                    + " ('0000000000000002', '01', 1, 'POS TERM', 'Test', -12.34, 7, 'M', 'C', '12345',"
                    + " '4111111111111111', '2022-06-10 19:27:53.000000', '2022-06-10 19:27:53.000000'),"
                    + " ('0000000000000001', '02', 2, NULL, NULL, 0, 0, NULL, NULL, NULL, NULL,"
                    + " '2022-06-10 19:27:53.000000', '2022-06-10 19:27:53.000000')");
        }

        DataLoaderIT.Result result = DataLoaderIT.load("--source=EBCDIC", "--data-dir=" + DATA, "--unload=" + out);

        assertThat(result.out()).contains("DALYTRAN.PS.INIT").contains("MISMATCH");
        RecordCodec codec = codec("CVTRA05Y", "TRAN-RECORD", CodePage.EBCDIC);
        List<byte[]> records = FixedLengthFile.split(
                Files.readAllBytes(out.resolve("EBCDIC/AWS.M2.CARDDEMO.DALYTRAN.PS.INIT")), 350);
        assertThat(records).hasSize(2);
        assertThat(codec.decode(records.get(0)).getString("TRAN-ID")).isEqualTo("0000000000000001");
        assertThat(codec.decode(records.get(1)).getDecimal("TRAN-AMT")).isEqualByComparingTo("-12.34");
        assertThat(codec.decode(records.get(1)).getString("TRAN-SOURCE")).isEqualTo("POS TERM  ");
    }

    @Test
    void refusesAnotherCodePageAndTheDataDirectory(@TempDir Path out) {
        assertThat(DataLoaderIT.load("--source=ASCII", "--replace", "--data-dir=" + DATA).exitCode()).isZero();

        DataLoaderIT.Result otherCodePage = DataLoaderIT.load("--source=EBCDIC", "--data-dir=" + DATA, "--unload=" + out);
        DataLoaderIT.Result overSource = DataLoaderIT.load("--source=ASCII", "--data-dir=" + DATA, "--unload=" + DATA);

        assertThat(otherCodePage.exitCode()).isEqualTo(DataLoaderCli.LOAD_FAILED);
        assertThat(otherCodePage.err()).contains("loaded from --source=ASCII");
        assertThat(overSource.exitCode()).isEqualTo(DataLoaderCli.USAGE);
        assertThat(overSource.err()).contains("must not be the data directory");
    }

    private static int onlyCvvDiffers(String file, CodePage codePage, Path out) throws IOException {
        FieldLayout cvv = codec("CVACT02Y", "CARD-RECORD", codePage).layout().field("CARD-CVV-CD", Set.of());
        List<byte[]> source = FixedLengthFile.split(Files.readAllBytes(DATA.resolve(file)), 150);
        List<byte[]> unloaded = FixedLengthFile.split(Files.readAllBytes(out.resolve(file)), 150);
        int changed = 0;
        for (int i = 0; i < source.size(); i++) {
            byte[] expected = source.get(i).clone();
            System.arraycopy(codePage.encode("000"), 0, expected, cvv.offset(), cvv.length());
            assertThat(unloaded.get(i)).isEqualTo(expected);
            changed += Arrays.equals(source.get(i), unloaded.get(i)) ? 0 : 1;
        }
        return changed;
    }

    private static Path copyOfSampleData(Path dir) throws IOException {
        Path data = dir.resolve("app/data");
        for (Path from : List.of(DATA, DATA.resolveSibling("cpy"))) {
            Path to = dir.resolve("app").resolve(from.getFileName());
            try (Stream<Path> files = Files.walk(from)) {
                for (Path f : files.toList()) {
                    Path target = to.resolve(from.relativize(f).toString());
                    if (Files.isDirectory(f)) {
                        Files.createDirectories(target);
                    } else {
                        Files.copy(f, target);
                    }
                }
            }
        }
        return data;
    }

    private static RecordCodec codec(String copybook, String record, CodePage codePage) throws IOException {
        RecordLayout layout = CopybookParser.parse(Files.readString(DATA.resolveSibling("cpy/" + copybook + ".cpy"),
                StandardCharsets.ISO_8859_1), record);
        return RecordCodec.of(layout, codePage);
    }

    private static void fill(byte[] record, RecordLayout layout, String field, byte value) {
        FieldLayout f = layout.fields().stream().filter(x -> x.name().equals(field)).findFirst().orElseThrow();
        Arrays.fill(record, f.offset(), f.offset() + f.length(), value);
    }

    private static void put(byte[] record, RecordLayout layout, String field, String text, CodePage codePage) {
        FieldLayout f = layout.fields().stream().filter(x -> x.name().equals(field)).findFirst().orElseThrow();
        System.arraycopy(codePage.encode(text), 0, record, f.offset(), f.length());
    }

    @Test
    void unloadLocksInTheReplaceClearOrderSoAConcurrentReplaceFinishes(@TempDir Path out) throws Exception {
        assertThat(DataLoaderIT.load("--source=EBCDIC", "--replace", "--sample-users", "--data-dir=" + DATA).exitCode())
                .isZero();
        try (Connection transactions = DataLoaderIT.connect("transaction");
             Connection accounts = DataLoaderIT.connect("account")) {
            transactions.setAutoCommit(false);
            accounts.setAutoCommit(false);
            try (Statement first = transactions.createStatement()) {
                // --replace truncates transaction.transactions first (CLEAR_ORDER) ...
                first.execute("LOCK TABLE transaction.transactions IN ACCESS EXCLUSIVE MODE");
            }
            java.util.concurrent.CompletableFuture<DataLoaderIT.Result> unload =
                    java.util.concurrent.CompletableFuture.supplyAsync(() -> DataLoaderIT.load("--source=EBCDIC",
                            "--sample-users", "--data-dir=" + DATA, "--unload=" + out));
            // wait until the unload is queued on that first lock, so it has requested no other
            long deadline = System.nanoTime() + java.util.concurrent.TimeUnit.SECONDS.toNanos(60);
            boolean waiting = false;
            while (!waiting && !unload.isDone() && System.nanoTime() < deadline) {
                try (Statement poll = accounts.createStatement();
                     java.sql.ResultSet rs = poll.executeQuery("SELECT count(*) FROM pg_locks WHERE NOT granted"
                             + " AND relation = (SELECT c.oid FROM pg_class c JOIN pg_namespace n"
                             + " ON n.oid = c.relnamespace WHERE n.nspname = 'transaction'"
                             + " AND c.relname = 'transactions')")) {
                    rs.next();
                    waiting = rs.getInt(1) > 0;
                }
                accounts.rollback();
                Thread.sleep(50);
            }
            assertThat(waiting).as("unload waits on transaction.transactions").isTrue();
            try (Statement later = accounts.createStatement()) {
                // ... then account tables: the waiting unload must not hold them
                later.execute("SET lock_timeout = '5s'");
                later.execute("LOCK TABLE account.accounts IN ACCESS EXCLUSIVE MODE");
            }
            accounts.commit();
            transactions.commit();
            DataLoaderIT.Result result = unload.get(60, java.util.concurrent.TimeUnit.SECONDS);
            assertThat(result.exitCode()).as(result.out() + result.err()).isZero();
        }
    }
}
