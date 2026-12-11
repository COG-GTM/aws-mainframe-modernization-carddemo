package com.carddemo.batch.intcalc.job;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import com.carddemo.batch.intcalc.domain.Account;
import com.carddemo.batch.intcalc.domain.DisclosureGroupKey;
import com.carddemo.batch.intcalc.domain.Transaction;
import com.carddemo.batch.intcalc.record.RecordCodecs;
import java.math.BigDecimal;
import java.time.Clock;
import java.time.LocalDateTime;
import java.time.ZoneOffset;
import java.util.ArrayList;
import java.util.List;
import org.junit.jupiter.api.Test;

class InterestCalculationJobTest {

    private static final Clock CLOCK = Clock.fixed(
            LocalDateTime.of(2022, 7, 18, 9, 5, 7, 123_456_789).toInstant(ZoneOffset.UTC), ZoneOffset.UTC);

    private final InMemoryFiles files = new InMemoryFiles();
    private FeeCalculator fees = FeeCalculator.NO_OP;

    private JobResult run() {
        return new InterestCalculationJob(files.tcatbal(), files.xrefRepo(), files.groupRepo(),
                files.accountRepo(), files.sink(), fees, CLOCK, "2022071800").run();
    }

    @Test
    void computesInterestPerCategoryAndAccumulatesIntoAccountBalance() {
        files.account(1, "GOLD", "1000.00").xref("4111111111111111", 1)
                .group("GOLD", "01", 1, "15.00").group("GOLD", "02", 1, "25.00")
                .balance(1, "01", 1, "1234.56")   // 15.432 -> 15.43
                .balance(1, "02", 1, "200.00");   //  4.1666 -> 4.16

        JobResult result = run();

        assertEquals(new JobResult(2, 2, 1), result);
        assertEquals(List.of(new BigDecimal("15.43"), new BigDecimal("4.16")),
                files.transactions.stream().map(Transaction::amount).toList());
        Account account = files.accounts.get(1L);
        assertEquals(new BigDecimal("1019.59"), account.getCurrBal());
        assertEquals(new BigDecimal("0.00"), account.getCurrCycCredit());
        assertEquals(new BigDecimal("0.00"), account.getCurrCycDebit());
    }

    @Test
    void fallsBackToDefaultDisclosureGroupWhenAccountGroupIsMissing() {
        files.account(1, "PLATINUM", "0.00").xref("4111111111111111", 1)
                .group("DEFAULT", "01", 1, "12.00")
                .balance(1, "01", 1, "1000.00");

        run();

        assertEquals(List.of(new DisclosureGroupKey("PLATINUM", "01", 1), new DisclosureGroupKey("DEFAULT", "01", 1)),
                files.groupReads);
        assertEquals(new BigDecimal("10.00"), files.transactions.get(0).amount());
        assertEquals(new BigDecimal("10.00"), files.accounts.get(1L).getCurrBal());
    }

    @Test
    void doesNotReadDefaultGroupWhenAccountGroupExists() {
        files.account(1, "GOLD", "0.00").xref("4111111111111111", 1)
                .group("GOLD", "01", 1, "12.00").group("DEFAULT", "01", 1, "99.00")
                .balance(1, "01", 1, "1000.00");

        run();

        assertEquals(List.of(new DisclosureGroupKey("GOLD", "01", 1)), files.groupReads);
        assertEquals(new BigDecimal("10.00"), files.transactions.get(0).amount());
    }

    @Test
    void abendsWhenDefaultDisclosureGroupIsAlsoMissing() {
        files.account(1, "PLATINUM", "0.00").xref("4111111111111111", 1)
                .balance(1, "01", 1, "1000.00");

        BatchAbendException e = assertThrows(BatchAbendException.class, this::run);

        assertEquals("23", e.getFileStatus());
        assertEquals(999, e.getAbendCode());
        assertTrue(e.getMessage().startsWith("ERROR READING DEFAULT DISCLOSURE GROUP"));
    }

    @Test
    void zeroRateWritesNoTransactionAndSkipsFees() {
        List<String> feeCalls = new ArrayList<>();
        fees = (bal, acct, grp) -> feeCalls.add(bal.tranTypeCd());
        files.account(1, "ZEROAPR", "500.00").xref("4111111111111111", 1)
                .group("ZEROAPR", "01", 1, "0.00").group("ZEROAPR", "02", 1, "10.00")
                .balance(1, "01", 1, "1000.00")
                .balance(1, "02", 1, "1200.00");

        JobResult result = run();

        assertEquals(new JobResult(2, 1, 1), result);
        assertEquals(List.of("02"), feeCalls);
        assertEquals(new BigDecimal("510.00"), files.accounts.get(1L).getCurrBal());
    }

    @Test
    void updatesPriorAccountOnEachAccountBreakAndLastAccountAtEndOfFile() {
        files.account(1, "G", "100.00").account(2, "G", "200.00").account(3, "G", "300.00")
                .xref("4000000000000001", 1).xref("4000000000000002", 2).xref("4000000000000003", 3)
                .group("G", "01", 1, "12.00").group("G", "01", 2, "24.00")
                .balance(1, "01", 1, "1000.00")  // 10.00
                .balance(1, "01", 2, "1000.00")  // 20.00
                .balance(2, "01", 1, "500.00")   //  5.00
                .balance(3, "01", 2, "50.00");   //  1.00

        JobResult result = run();

        assertEquals(new JobResult(4, 4, 3), result);
        assertEquals(List.of(1L, 2L, 3L), files.rewrites);
        assertEquals(new BigDecimal("130.00"), files.accounts.get(1L).getCurrBal());
        assertEquals(new BigDecimal("205.00"), files.accounts.get(2L).getCurrBal());
        assertEquals(new BigDecimal("301.00"), files.accounts.get(3L).getCurrBal());
        assertEquals(List.of("4000000000000001", "4000000000000001", "4000000000000002", "4000000000000003"),
                files.transactions.stream().map(Transaction::cardNum).toList());
    }

    @Test
    void accountWithOnlyZeroRateCategoriesIsStillRewrittenWithCyclesCleared() {
        files.account(1, "Z", "100.00").xref("4000000000000001", 1)
                .group("Z", "01", 1, "0.00")
                .balance(1, "01", 1, "1000.00");

        run();

        Account account = files.accounts.get(1L);
        assertEquals(List.of(1L), files.rewrites);
        assertEquals(new BigDecimal("100.00"), account.getCurrBal());
        assertEquals(new BigDecimal("0.00"), account.getCurrCycCredit());
        assertEquals(new BigDecimal("0.00"), account.getCurrCycDebit());
        assertTrue(files.transactions.isEmpty());
    }

    @Test
    void emptyInputUpdatesNothing() {
        files.account(1, "G", "100.00");

        assertEquals(new JobResult(0, 0, 0), run());
        assertTrue(files.rewrites.isEmpty());
        assertTrue(files.transactions.isEmpty());
    }

    @Test
    void buildsInterestTransactionLikeParagraph1300BWriteTx() {
        files.account(12345678901L, "G", "0.00").xref("4111222233334444", 12345678901L)
                .group("G", "01", 1, "18.00").group("G", "03", 2, "18.00")
                .balance(12345678901L, "01", 1, "1000.00")
                .balance(12345678901L, "03", 2, "-500.00");

        run();

        Transaction first = files.transactions.get(0);
        assertEquals("2022071800000001", first.tranId());
        assertEquals("2022071800000002", files.transactions.get(1).tranId());
        assertEquals("01", first.tranTypeCd());
        assertEquals(5, first.tranCatCd());
        assertEquals("System", first.source());
        assertEquals("Int. for a/c 12345678901", first.description());
        assertEquals(new BigDecimal("15.00"), first.amount());
        assertEquals(new BigDecimal("-7.50"), files.transactions.get(1).amount());
        assertEquals(0L, first.merchantId());
        assertEquals("", first.merchantName());
        assertEquals("4111222233334444", first.cardNum());
        assertEquals("2022-07-18-09.05.07.120000", first.origTs());
        assertEquals(first.origTs(), first.procTs());

        String record = RecordCodecs.formatTransaction(first);
        assertEquals(350, record.length());
        assertEquals("2022071800000001" + "01" + "0005" + "System    ", record.substring(0, 32));
        assertEquals("Int. for a/c 12345678901" + " ".repeat(76), record.substring(32, 132));
        assertEquals("0000000150{" + "000000000", record.substring(132, 152));
        assertEquals(" ".repeat(110), record.substring(152, 262));
        assertEquals("4111222233334444" + "2022-07-18-09.05.07.120000" + "2022-07-18-09.05.07.120000",
                record.substring(262, 330));
        assertEquals(" ".repeat(20), record.substring(330));
        assertEquals("0000000075}", RecordCodecs.formatTransaction(files.transactions.get(1)).substring(132, 143));
    }

    @Test
    void transactionIdSequenceContinuesAcrossAccounts() {
        files.account(1, "G", "0").account(2, "G", "0")
                .xref("4000000000000001", 1).xref("4000000000000002", 2)
                .group("G", "01", 1, "12.00")
                .balance(1, "01", 1, "1.00").balance(2, "01", 1, "1.00");

        run();

        assertEquals(List.of("2022071800000001", "2022071800000002"),
                files.transactions.stream().map(Transaction::tranId).toList());
    }

    @Test
    void abendsWhenAccountIsNotOnFile() {
        files.xref("4000000000000001", 1).group("G", "01", 1, "12.00").balance(1, "01", 1, "1.00");

        BatchAbendException e = assertThrows(BatchAbendException.class, this::run);

        assertEquals("23", e.getFileStatus());
        assertTrue(e.getMessage().startsWith("ERROR READING ACCOUNT FILE"));
    }

    @Test
    void abendsWhenXrefIsNotOnFile() {
        files.account(1, "G", "0").group("G", "01", 1, "12.00").balance(1, "01", 1, "1.00");

        BatchAbendException e = assertThrows(BatchAbendException.class, this::run);

        assertEquals("23", e.getFileStatus());
        assertTrue(e.getMessage().startsWith("ERROR READING XREF FILE"));
    }

    @Test
    void abendsWithStatus02WhenAlternateKeyHasDuplicates() {
        files.account(1, "G", "0").xref("4000000000000001", 1).xref("4000000000000009", 1)
                .group("G", "01", 1, "12.00").balance(1, "01", 1, "1.00");

        BatchAbendException e = assertThrows(BatchAbendException.class, this::run);

        assertEquals("02", e.getFileStatus());
    }

    @Test
    void abendsWhenRewriteFailsAndKeepsEarlierWrites() {
        files.account(1, "G", "0").xref("4000000000000001", 1)
                .group("G", "01", 1, "12.00").balance(1, "01", 1, "100.00");
        files.failRewriteWithStatus = "21";

        BatchAbendException e = assertThrows(BatchAbendException.class, this::run);

        assertEquals("21", e.getFileStatus());
        assertTrue(e.getMessage().startsWith("ERROR RE-WRITING ACCOUNT FILE"));
        assertEquals(1, files.transactions.size());
    }

    @Test
    void rejectsParmDateLongerThanTenCharacters() {
        assertThrows(IllegalArgumentException.class, () -> new InterestCalculationJob(files.tcatbal(),
                files.xrefRepo(), files.groupRepo(), files.accountRepo(), files.sink(), fees, CLOCK, "20220718000"));
    }

    @Test
    void formatsDb2TimestampAndIoStatusLikeCobol() {
        assertEquals("2026-01-02-03.04.05.990000",
                InterestCalculationJob.db2FormatTimestamp(LocalDateTime.of(2026, 1, 2, 3, 4, 5, 999_999_999)));
        assertEquals("0023", InterestCalculationJob.displayIoStatus("23"));
        assertEquals("9001", InterestCalculationJob.displayIoStatus("9\u0001"));
    }
}
