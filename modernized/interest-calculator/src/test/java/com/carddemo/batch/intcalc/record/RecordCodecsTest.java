package com.carddemo.batch.intcalc.record;

import static org.junit.jupiter.api.Assertions.assertEquals;

import com.carddemo.batch.intcalc.domain.Account;
import com.carddemo.batch.intcalc.domain.CardXref;
import com.carddemo.batch.intcalc.domain.DisclosureGroup;
import com.carddemo.batch.intcalc.domain.TranCatBalance;
import java.math.BigDecimal;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;

class RecordCodecsTest {

    @ParameterizedTest
    @CsvSource({
            "0000000000{, 0.00",
            "0000000194{, 19.40",
            "0000012345E, 1234.55",
            "0000012345N, -1234.55",
            "0000000000}, 0.00",
            "00000000123, 1.23"
    })
    void decodesZonedDecimalWithOverpunchedSign(String field, String expected) {
        assertEquals(new BigDecimal(expected), CobolFields.parseSigned(field, 2));
    }

    @Test
    void encodesZonedDecimalAndTruncatesLikeCobolMove() {
        assertEquals("0000012345E", CobolFields.signed(new BigDecimal("1234.555"), 9, 2));
        assertEquals("0000012345N", CobolFields.signed(new BigDecimal("-1234.555"), 9, 2));
        assertEquals("0000000000{", CobolFields.signed(BigDecimal.ZERO, 9, 2));
        assertEquals(new BigDecimal("234567890.12"), CobolFields.truncate(new BigDecimal("1234567890.129"), 9, 2));
        assertEquals("000123", CobolFields.unsigned(1_000_123, 6));
    }

    @Test
    void parsesSampleTranCatBalanceAndDisclosureGroupRecords() {
        TranCatBalance bal = RecordCodecs.parseTranCatBalance("000000000010100010000012345E" + " ".repeat(22));
        assertEquals(new TranCatBalance(1, "01", 1, new BigDecimal("1234.55")), bal);

        DisclosureGroup group = RecordCodecs.parseDisclosureGroup("DEFAULT   01000100150{" + "0".repeat(28));
        assertEquals("DEFAULT", group.key().acctGroupId());
        assertEquals("01", group.key().tranTypeCd());
        assertEquals(1, group.key().tranCatCd());
        assertEquals(new BigDecimal("15.00"), group.intRate());
        assertEquals("DEFAULT   01000100150{" + " ".repeat(28), RecordCodecs.formatDisclosureGroup(group));
    }

    @Test
    void parsesCardXrefFromTrimmedSampleLine() {
        CardXref xref = RecordCodecs.parseCardXref(String.format("%-50s", "050002445376574000000005000000000050"));
        assertEquals(new CardXref("0500024453765740", 50, 50), xref);
    }

    @Test
    void accountRoundTripPreservesEveryByteIncludingFiller() {
        String record = "00000000001Y00000001940{00000020200{00000010200{2014-11-202025-05-202025-05-20"
                + "00000001000{00000000050}A000000000GOLD      " + String.format("%-178s", "opaque filler 123");
        Account account = RecordCodecs.parseAccount(record);

        assertEquals(1L, account.getAcctId());
        assertEquals(new BigDecimal("194.00"), account.getCurrBal());
        assertEquals(new BigDecimal("2020.00"), account.getCreditLimit());
        assertEquals(new BigDecimal("100.00"), account.getCurrCycCredit());
        assertEquals(new BigDecimal("-5.00"), account.getCurrCycDebit());
        assertEquals("GOLD", account.getGroupId());
        assertEquals(record, RecordCodecs.formatAccount(account));
    }
}
