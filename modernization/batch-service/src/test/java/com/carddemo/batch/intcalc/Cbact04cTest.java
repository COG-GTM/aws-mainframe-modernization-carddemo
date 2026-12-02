package com.carddemo.batch.intcalc;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import com.carddemo.batch.framework.BatchAbendException;
import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.cobol.ZonedDecimal;
import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.time.LocalDateTime;
import java.util.ArrayList;
import java.util.List;
import org.junit.jupiter.api.Test;

class Cbact04cTest {

    private static final LocalDateTime RUN = LocalDateTime.of(2022, 7, 18, 9, 5, 7, 123_456_789);
    private final List<String> applied = new ArrayList<>();
    private final AccountInterestCycles accounts = (acct, parm, total) -> {
        applied.add(acct + ":" + parm + ":" + total);
        return total;
    };

    private static byte[] ascii(String s) {
        return s.getBytes(StandardCharsets.US_ASCII);
    }

    private static byte[] tcatbal(long acct, String type, int cat, String balance) {
        return ascii(String.format("%011d%s%04d%s%22s", acct, type, cat,
                ZonedDecimal.encode(new BigDecimal(balance), 11, 2, true), ""));
    }

    private static byte[] xref(String card, long acct) {
        return ascii(String.format("%-16s%09d%011d%14s", card, 1, acct, ""));
    }

    private static byte[] account(long acct, String group) {
        String record = String.format("%011d", acct) + " ".repeat(101) + String.format("%-10s", group);
        return ascii(String.format("%-300s", record));
    }

    private static byte[] disc(String group, String type, int cat, String rate) {
        return ascii(String.format("%-10s%s%04d%s%28s", group, type, cat,
                ZonedDecimal.encode(new BigDecimal(rate), 6, 2, true), ""));
    }

    private Cbact04c program(List<byte[]> discgrp) {
        return new Cbact04c(CodePage.ASCII, "2022071800", RUN,
                List.of(xref("4111000000000001", 1), xref("4111000000000002", 2)),
                List.of(account(1, "A"), account(2, "B")), discgrp, accounts);
    }

    private static String record(Cbact04c.Result result, int index) {
        return new String(result.transact(), index * Cbact04c.TRAN_LENGTH, Cbact04c.TRAN_LENGTH,
                StandardCharsets.US_ASCII);
    }

    @Test
    void monthlyInterestTruncatesTowardZeroAtScaleTwo() {
        assertThat(Cbact04c.monthlyInterest(new BigDecimal("1234.56"), new BigDecimal("15.00")))
                .isEqualByComparingTo("15.43");
        assertThat(Cbact04c.monthlyInterest(new BigDecimal("-1234.56"), new BigDecimal("15.00")))
                .isEqualByComparingTo("-15.43");
        assertThat(Cbact04c.monthlyInterest(new BigDecimal("0.79"), new BigDecimal("15.00")))
                .isEqualByComparingTo("0.00");
        assertThat(Cbact04c.monthlyInterest(BigDecimal.ZERO, new BigDecimal("25.00"))).isEqualByComparingTo("0");
    }

    @Test
    void writesOneTransactionPerCategoryAndSkipsTheLastAccountRewrite() {
        Cbact04c.Result result = program(List.of(disc("A", "01", 1, "15.00"), disc("A", "01", 2, "0.00"),
                disc("DEFAULT", "01", 1, "10.00"), disc("DEFAULT", "01", 2, "25.00")))
                .run(List.of(tcatbal(1, "01", 1, "1234.56"), tcatbal(1, "01", 2, "500.00"),
                        tcatbal(2, "01", 1, "1200.00"), tcatbal(2, "01", 2, "-100.00")));

        // account 1: category 2 has a zero rate (no transaction); account 2: group B falls back to DEFAULT
        assertThat(result.transactions()).isEqualTo(3);
        assertThat(applied).containsExactly("1:2022071800:15.43");
        assertThat(result.accountsRewritten()).isEqualTo(1);

        String first = record(result, 0);
        assertThat(first).hasSize(350);
        assertThat(first.substring(0, 16)).isEqualTo("2022071800000001");
        assertThat(first.substring(16, 22)).isEqualTo("010005");
        assertThat(first.substring(22, 32)).isEqualTo("System    ");
        assertThat(first.substring(32, 132)).isEqualTo(String.format("%-100s", "Int. for a/c 00000000001"));
        assertThat(ZonedDecimal.decode(first.substring(132, 143), 2, true)).isEqualByComparingTo("15.43");
        assertThat(first.substring(143, 152)).isEqualTo("000000000");
        assertThat(first.substring(152, 262)).isBlank();
        assertThat(first.substring(262, 278)).isEqualTo("4111000000000001");
        assertThat(first.substring(278, 304)).isEqualTo("2022-07-18-09.05.07.120000");
        assertThat(first.substring(304, 330)).isEqualTo("2022-07-18-09.05.07.120000");
        assertThat(first.substring(330)).isBlank();

        assertThat(record(result, 1).substring(0, 16)).isEqualTo("2022071800000002");
        assertThat(ZonedDecimal.decode(record(result, 1).substring(132, 143), 2, true))
                .isEqualByComparingTo("10.00");
        assertThat(record(result, 1).substring(262, 278)).isEqualTo("4111000000000002");
        assertThat(ZonedDecimal.decode(record(result, 2).substring(132, 143), 2, true))
                .isEqualByComparingTo("-2.08");
    }

    @Test
    void zeroBalanceStillWritesAZeroTransactionAndZeroRateWritesNone() {
        Cbact04c.Result result = program(List.of(disc("A", "01", 1, "15.00"), disc("A", "01", 2, "0.00"),
                disc("B", "01", 1, "0.00")))
                .run(List.of(tcatbal(1, "01", 1, "0.00"), tcatbal(1, "01", 2, "999.99"),
                        tcatbal(2, "01", 1, "500.00")));

        assertThat(result.transactions()).isEqualTo(1);
        assertThat(ZonedDecimal.decode(record(result, 0).substring(132, 143), 2, true)).isZero();
        assertThat(applied).containsExactly("1:2022071800:0.00");
    }

    @Test
    void emptyInputWritesAndRewritesNothing() {
        Cbact04c.Result result = program(List.of()).run(List.of());
        assertThat(result.transact()).isEmpty();
        assertThat(applied).isEmpty();
    }

    @Test
    void missingDefaultRateAccountOrXrefAbends() {
        assertThatThrownBy(() -> program(List.of(disc("A", "01", 1, "15.00")))
                .run(List.of(tcatbal(2, "01", 1, "1.00"))))
                .isInstanceOf(BatchAbendException.class).hasMessageContaining("1200-A-GET-DEFAULT-INT-RATE");
        assertThatThrownBy(() -> program(List.of()).run(List.of(tcatbal(3, "01", 1, "1.00"))))
                .isInstanceOf(BatchAbendException.class).hasMessageContaining("1100-GET-ACCT-DATA");
        Cbact04c noXref = new Cbact04c(CodePage.ASCII, "2022071800", RUN, List.of(), List.of(account(1, "A")),
                List.of(), accounts);
        assertThatThrownBy(() -> noXref.run(List.of(tcatbal(1, "01", 1, "1.00"))))
                .isInstanceOf(BatchAbendException.class).hasMessageContaining("1110-GET-XREF-DATA");
    }

    @Test
    void accountWithSeveralCardsAbendsOnXrefStatus02() {
        Cbact04c severalCards = new Cbact04c(CodePage.ASCII, "2022071800", RUN,
                List.of(xref("4111000000000001", 1), xref("4111000000000099", 1)), List.of(account(1, "A")),
                List.of(disc("A", "01", 1, "15.00")), accounts);
        assertThatThrownBy(() -> severalCards.run(List.of(tcatbal(1, "01", 1, "100.00"))))
                .isInstanceOf(BatchAbendException.class).hasMessageContaining("1110-GET-XREF-DATA");
    }

    @Test
    void failedAccountRewriteAbendsInUpdateAccount() {
        Cbact04c failing = new Cbact04c(CodePage.ASCII, "2022071800", RUN, List.of(xref("4111000000000001", 1),
                xref("4111000000000002", 2)), List.of(account(1, "A"), account(2, "A")),
                List.of(disc("A", "01", 1, "15.00")), (a, p, t) -> {
                    throw new IllegalStateException("409 CONFLICT");
                });
        assertThatThrownBy(() -> failing.run(List.of(tcatbal(1, "01", 1, "1.00"), tcatbal(2, "01", 1, "1.00"))))
                .isInstanceOf(BatchAbendException.class).hasMessageContaining("1050-UPDATE-ACCOUNT");
    }

    @Test
    void replayWhoseStoredAmountDiffersAbendsInUpdateAccount() {
        Cbact04c replay = new Cbact04c(CodePage.ASCII, "2022071800", RUN, List.of(xref("4111000000000001", 1),
                xref("4111000000000002", 2)), List.of(account(1, "A"), account(2, "A")),
                List.of(disc("A", "01", 1, "15.00")), (a, p, t) -> new BigDecimal("99.99"));
        assertThatThrownBy(() -> replay.run(List.of(tcatbal(1, "01", 1, "100.00"), tcatbal(2, "01", 1, "1.00"))))
                .isInstanceOf(BatchAbendException.class).hasMessageContaining("1050-UPDATE-ACCOUNT")
                .hasMessageContaining("CYCLE STORED WITH 99.99");
    }

    @Test
    void ebcdicRecordsDecodeAndEncodeInTheirCodePage() {
        CodePage e = CodePage.EBCDIC;
        Cbact04c program = new Cbact04c(e, "2022071800", RUN,
                List.of(e.encode(new String(xref("4111000000000001", 1), StandardCharsets.US_ASCII))),
                List.of(e.encode(new String(account(1, "A"), StandardCharsets.US_ASCII))),
                List.of(e.encode(new String(disc("A", "01", 1, "12.00"), StandardCharsets.US_ASCII))), accounts);
        Cbact04c.Result result = program.run(List.of(
                e.encode(new String(tcatbal(1, "01", 1, "-100.00"), StandardCharsets.US_ASCII))));
        String record = e.decode(result.transact(), 0, Cbact04c.TRAN_LENGTH);
        assertThat(ZonedDecimal.decode(record.substring(132, 143), 2, true)).isEqualByComparingTo("-1.00");
    }
}
