package com.carddemo.batch.intcalc.file;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import com.carddemo.batch.intcalc.InterestCalculatorApp;
import com.carddemo.batch.intcalc.domain.Account;
import com.carddemo.batch.intcalc.domain.Transaction;
import com.carddemo.batch.intcalc.record.RecordCodecs;
import java.io.IOException;
import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermissions;
import java.time.Clock;
import java.time.Instant;
import java.time.ZoneOffset;
import java.util.List;
import java.util.stream.Stream;
import org.junit.jupiter.api.Assumptions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

/** Runs the CLI end to end against fixed-length files. */
class FileBasedRunTest {

    private static final Clock CLOCK = Clock.fixed(Instant.parse("2022-07-18T10:11:12.34Z"), ZoneOffset.UTC);

    @TempDir
    Path dir;

    private static String account(String id, String bal, String group) {
        return id + "Y" + bal + "00000500000{00000100000{2014-11-202025-05-202025-05-20"
                + "00000001000{00000000500{" + "12345     " + String.format("%-10s", group) + " ".repeat(178);
    }

    private void write(String name, String... lines) throws IOException {
        Files.write(dir.resolve(name), List.of(lines), StandardCharsets.ISO_8859_1);
    }

    @Test
    void postsInterestAndRewritesAccountFile() throws IOException {
        write("tcatbal.txt",
                "000000000010100010000010000{",   // 1000.00, trailing FILLER trimmed
                "000000000010200010000002000{\r", // 200.00, CRLF line
                "000000000020100010000005000{");  // 500.00
        write("cardxref.txt",
                "411111111111111100000000100000000001",
                "422222222222222200000000200000000002");
        write("discgrp.txt",
                "GOLD      01000100150{" + "0".repeat(28),
                "GOLD      02000100250{" + "0".repeat(28),
                "DEFAULT   01000100120{" + "0".repeat(28));
        write("acctdata.txt",
                account("00000000001", "00000001000{", "GOLD"),
                account("00000000002", "00000002000{", "SILVER"));

        int rc = InterestCalculatorApp.run(new String[] {"2022071800", "--data-dir", dir.toString(),
                "--transact", dir.resolve("systran.txt").toString()}, CLOCK);

        assertEquals(InterestCalculatorApp.EXIT_OK, rc);
        List<String> out = Files.readAllLines(dir.resolve("systran.txt"), StandardCharsets.ISO_8859_1);
        assertEquals(3, out.size());
        assertTrue(out.stream().allMatch(line -> line.length() == RecordCodecs.TRAN_LENGTH));
        List<Transaction> trans = out.stream().map(RecordCodecs::parseTransaction).toList();
        assertEquals(List.of("2022071800000001", "2022071800000002", "2022071800000003"),
                trans.stream().map(Transaction::tranId).toList());
        assertEquals(List.of(new BigDecimal("12.50"), new BigDecimal("4.16"), new BigDecimal("5.00")),
                trans.stream().map(Transaction::amount).toList());
        assertEquals("4222222222222222", trans.get(2).cardNum());
        assertEquals("2022-07-18-10.11.12.340000", trans.get(0).origTs());

        List<Account> accounts = Files.readAllLines(dir.resolve("acctdata.txt"), StandardCharsets.ISO_8859_1)
                .stream().map(RecordCodecs::parseAccount).toList();
        assertEquals(new BigDecimal("116.66"), accounts.get(0).getCurrBal());
        assertEquals(new BigDecimal("205.00"), accounts.get(1).getCurrBal());
        assertEquals(new BigDecimal("0.00"), accounts.get(1).getCurrCycCredit());
        assertEquals(new BigDecimal("0.00"), accounts.get(1).getCurrCycDebit());
        assertEquals(new BigDecimal("50000.00"), accounts.get(1).getCreditLimit());
    }

    @Test
    void abendDeletesTransactOutputAndReturnsNonZero() throws IOException {
        write("tcatbal.txt", "000000000010100010000100000{");
        write("cardxref.txt", "411111111111111100000000100000000001");
        write("discgrp.txt", "GOLD      01000100150{");
        write("acctdata.txt", account("00000000001", "00000010000{", "SILVER"));
        Path transact = dir.resolve("systran.txt");

        int rc = InterestCalculatorApp.run(new String[] {"2022071800", "--data-dir", dir.toString(),
                "--transact", transact.toString()}, CLOCK);

        assertEquals(InterestCalculatorApp.EXIT_ABEND, rc);
        assertFalse(Files.exists(transact));
    }

    @Test
    void invalidBalanceDigitsAbendAndDeleteTransactOutput() throws IOException {
        write("tcatbal.txt", "000000000010100010000010000{", "00000000001020001000000X000{");
        write("cardxref.txt", "411111111111111100000000100000000001");
        write("discgrp.txt", "GOLD      01000100150{", "GOLD      02000100150{");
        write("acctdata.txt", account("00000000001", "00000001000{", "GOLD"));
        Path transact = dir.resolve("systran.txt");

        int rc = InterestCalculatorApp.run(new String[] {"2022071800", "--data-dir", dir.toString(),
                "--transact", transact.toString()}, CLOCK);

        assertEquals(InterestCalculatorApp.EXIT_ABEND, rc);
        assertFalse(Files.exists(transact));
    }

    @Test
    void accountCommitFailureDeletesTransactOutput() throws IOException {
        write("tcatbal.txt", "000000000010100010000010000{");
        write("cardxref.txt", "411111111111111100000000100000000001");
        write("discgrp.txt", "GOLD      01000100150{");
        write("acctdata.txt", account("00000000001", "00000001000{", "GOLD"));
        Path blocked = Files.createDirectory(dir.resolve("blocked"));
        Files.writeString(blocked.resolve("keep"), "x");
        Path transact = dir.resolve("systran.txt");

        int rc = InterestCalculatorApp.run(new String[] {"2022071800", "--data-dir", dir.toString(),
                "--acctfile-out", blocked.toString(), "--transact", transact.toString()}, CLOCK);

        assertEquals(InterestCalculatorApp.EXIT_ABEND, rc);
        assertFalse(Files.exists(transact));
    }

    @Test
    void inputFailureBeforeOpeningTransactKeepsExistingFile() throws IOException {
        write("systran.txt", "previous run");

        int rc = InterestCalculatorApp.run(new String[] {"2022071800", "--data-dir", dir.toString(),
                "--transact", dir.resolve("systran.txt").toString()}, CLOCK);

        assertEquals(InterestCalculatorApp.EXIT_ABEND, rc);
        assertEquals(List.of("previous run"), Files.readAllLines(dir.resolve("systran.txt")));
    }

    @Test
    void rejectsTransactPathThatCollidesWithAccountOutput() {
        String out = dir.resolve("out.txt").toString();
        assertEquals(InterestCalculatorApp.EXIT_USAGE, InterestCalculatorApp.run(new String[] {"2022071800",
                "--data-dir", dir.toString(), "--acctfile-out", out, "--transact", out}, CLOCK));
    }

    @Test
    void rejectsAccountOutputThatCollidesWithAnInput() throws IOException {
        write("tcatbal.txt");
        assertEquals(InterestCalculatorApp.EXIT_USAGE, InterestCalculatorApp.run(new String[] {"2022071800",
                "--data-dir", dir.toString(), "--acctfile-out", dir.resolve("tcatbal.txt").toString()}, CLOCK));
    }

    @Test
    void rejectsTransactSymlinkToAnInput() throws IOException {
        write("discgrp.txt", "GOLD      01000100150{");
        Path link = Files.createSymbolicLink(dir.resolve("systran.txt"), dir.resolve("discgrp.txt"));
        assertEquals(InterestCalculatorApp.EXIT_USAGE, InterestCalculatorApp.run(new String[] {"2022071800",
                "--data-dir", dir.toString(), "--transact", link.toString()}, CLOCK));
        assertEquals(List.of("GOLD      01000100150{"), Files.readAllLines(dir.resolve("discgrp.txt")));
    }

    @Test
    void inPlaceUpdateKeepsSymlinkedAccountMaster() throws IOException {
        write("tcatbal.txt", "000000000010100010000010000{");
        write("cardxref.txt", "411111111111111100000000100000000001");
        write("discgrp.txt", "GOLD      01000100150{");
        write("master.txt", account("00000000001", "00000001000{", "GOLD"));
        Files.setPosixFilePermissions(dir.resolve("master.txt"), PosixFilePermissions.fromString("rw-r-----"));
        Path link = Files.createSymbolicLink(dir.resolve("acctdata.txt"), dir.resolve("master.txt"));

        int rc = InterestCalculatorApp.run(new String[] {"2022071800", "--data-dir", dir.toString(),
                "--transact", dir.resolve("systran.txt").toString()}, CLOCK);

        assertEquals(InterestCalculatorApp.EXIT_OK, rc);
        assertTrue(Files.isSymbolicLink(link));
        assertEquals(PosixFilePermissions.fromString("rw-r-----"), Files.getPosixFilePermissions(dir.resolve("master.txt")));
        assertEquals(new BigDecimal("112.50"), RecordCodecs.parseAccount(
                Files.readAllLines(dir.resolve("master.txt"), StandardCharsets.ISO_8859_1).get(0)).getCurrBal());
    }

    @Test
    void writesAccountSnapshotEvenWhenNoAccountChanges() throws IOException {
        write("tcatbal.txt");
        write("cardxref.txt");
        write("discgrp.txt");
        write("acctdata.txt", account("00000000001", "00000001000{", "GOLD"));
        Path snapshot = dir.resolve("acct-out.txt");

        int rc = InterestCalculatorApp.run(new String[] {"2022071800", "--data-dir", dir.toString(),
                "--acctfile-out", snapshot.toString(), "--transact", dir.resolve("systran.txt").toString()}, CLOCK);

        assertEquals(InterestCalculatorApp.EXIT_OK, rc);
        assertEquals(Files.readAllLines(dir.resolve("acctdata.txt")), Files.readAllLines(snapshot));
    }

    @Test
    void missingInputFileAbends() {
        int rc = InterestCalculatorApp.run(new String[] {"2022071800", "--data-dir", dir.toString(),
                "--transact", dir.resolve("systran.txt").toString()}, CLOCK);
        assertEquals(InterestCalculatorApp.EXIT_ABEND, rc);
    }

    @Test
    void usageErrorWithoutParmDate() {
        assertEquals(InterestCalculatorApp.EXIT_USAGE, InterestCalculatorApp.run(new String[0], CLOCK));
    }

    @Test
    void runsAgainstRepositorySampleData() throws IOException {
        Path sample = Path.of("../../app/data/ASCII");
        Assumptions.assumeTrue(Files.isDirectory(sample), "sample data not present");
        for (String f : List.of("tcatbal.txt", "cardxref.txt", "discgrp.txt", "acctdata.txt")) {
            Files.copy(sample.resolve(f), dir.resolve(f));
        }
        Path transact = dir.resolve("systran.txt");

        int rc = InterestCalculatorApp.run(new String[] {"2022071800", "--data-dir", dir.toString(),
                "--transact", transact.toString()}, CLOCK);

        assertEquals(InterestCalculatorApp.EXIT_OK, rc);
        try (Stream<String> lines = Files.lines(transact, StandardCharsets.ISO_8859_1)) {
            List<Transaction> trans = lines.map(RecordCodecs::parseTransaction).toList();
            assertFalse(trans.isEmpty());
            assertTrue(trans.stream().allMatch(t -> t.amount().signum() == 0), "sample balances are all zero");
        }
    }
}
