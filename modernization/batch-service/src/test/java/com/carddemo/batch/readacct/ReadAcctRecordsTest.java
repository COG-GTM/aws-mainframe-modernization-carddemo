package com.carddemo.batch.readacct;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import com.carddemo.batch.framework.BatchAbendException;
import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.cobol.record.LineSequentialFile;
import com.carddemo.common.testsupport.CarddemoPaths;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.Arrays;
import java.util.HexFormat;
import java.util.List;
import org.junit.jupiter.api.Test;

/** CBACT01C record building; byte parity with GnuCOBOL is proven by the golden set (verification GoldenSetIT). */
class ReadAcctRecordsTest {

    private static byte[] account(int index) throws Exception {
        byte[] data = Files.readAllBytes(CarddemoPaths.find("app/data/ASCII/acctdata.txt"));
        List<LineSequentialFile.Line> lines = LineSequentialFile.read(data, ReadAcctRecords.ACCOUNT_LENGTH);
        return lines.get(index).record();
    }

    private static String text(byte[] bytes, int from, int to) {
        return new String(bytes, from, to - from, StandardCharsets.ISO_8859_1);
    }

    @Test
    void writesTheFourRecordsOfOneAccount() throws Exception {
        ReadAcctRecords.Output out = new ReadAcctRecords(CodePage.ASCII).process(account(0), 1);

        assertThat(out.out()).hasSize(ReadAcctRecords.OUT_LENGTH);
        assertThat(text(out.out(), 0, 24)).isEqualTo("00000000001Y00000001940{");
        assertThat(text(out.out(), 68, 78)).as("COBDATFT YYYY-MM-DD -> YYYYMMDD").isEqualTo("20250520  ");
        assertThat(HexFormat.of().formatHex(out.out(), 90, 97)).as("2525.00 when the debit is zero")
                .isEqualTo("0000000252500c");
        assertThat(out.array()).hasSize(ReadAcctRecords.ARRAY_LENGTH);
        assertThat(text(out.array(), 49, 61)).isEqualTo("00000010250}");
        assertThat(HexFormat.of().formatHex(out.array(), 61, 68)).isEqualTo("0000000250000d");
        assertThat(text(out.array(), 68, 80)).as("INITIALIZE: unsigned zero").isEqualTo("000000000000");
        assertThat(text(out.array(), 106, 110)).isEqualTo("    ");
        assertThat(text(out.vb1(), 0, 12)).isEqualTo("00000000001Y");
        assertThat(out.vb2()).hasSize(ReadAcctRecords.VB2_LENGTH);
        assertThat(text(out.vb2(), 35, 39)).isEqualTo("2025");
    }

    /** OUT-ACCT-CURR-CYC-DEBIT is only moved for a zero debit: otherwise the record area's last contents are written. */
    @Test
    void aNonZeroDebitKeepsWhatTheRecordAreaHeld() throws Exception {
        byte[] debit = account(0);
        System.arraycopy("00000001234D".getBytes(StandardCharsets.ISO_8859_1), 0, debit, 90, 12);
        ReadAcctRecords cbact01c = new ReadAcctRecords(CodePage.ASCII);

        assertThat(Arrays.copyOfRange(cbact01c.process(debit, 1).out(), 90, 97)).as("LOW-VALUES before any MOVE")
                .containsOnly(0);
        cbact01c.process(account(1), 2);
        assertThat(HexFormat.of().formatHex(cbact01c.process(debit, 3).out(), 90, 97)).isEqualTo("0000000252500c");
    }

    @Test
    void variableRecordsCarryAnRdw() {
        assertThat(ReadAcctRecords.variable(new byte[12])).startsWith(0, 16, 0, 0).hasSize(16);
    }

    @Test
    void aBadRecordAbends() {
        assertThatThrownBy(() -> new ReadAcctRecords(CodePage.ASCII).process(new byte[10], 7))
                .isInstanceOf(BatchAbendException.class).hasMessageContaining("record 7");
        byte[] bad = new byte[ReadAcctRecords.ACCOUNT_LENGTH];
        java.util.Arrays.fill(bad, (byte) '0');
        System.arraycopy("0000X0001940{".getBytes(StandardCharsets.ISO_8859_1), 0, bad, 11, 13);
        assertThatThrownBy(() -> new ReadAcctRecords(CodePage.ASCII).process(bad, 3))
                .isInstanceOf(BatchAbendException.class).hasMessageContaining("record 3 has an invalid amount")
                .hasNoCause().satisfies(e -> assertThat(e.getMessage()).doesNotContain("X0001940"));
    }
}
