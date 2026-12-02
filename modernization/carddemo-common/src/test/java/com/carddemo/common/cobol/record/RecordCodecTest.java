package com.carddemo.common.cobol.record;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import com.carddemo.common.cobol.CobolDecimal;
import com.carddemo.common.cobol.CobolText;
import com.carddemo.common.cobol.CodePage;
import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;
import org.junit.jupiter.api.Test;

class RecordCodecTest {

    private final RecordLayout account = Copybooks.record("CVACT01Y", "ACCOUNT-RECORD");
    private final RecordLayout export = Copybooks.record("CVEXPORT", "EXPORT-RECORD");

    @Test
    void encodesAccountInBothCodePages() {
        DecodedRecord record = DecodedRecord.empty(account)
                .set("ACCT-ID", 42L)
                .set("ACCT-ACTIVE-STATUS", "Y")
                .set("ACCT-CURR-BAL", new BigDecimal("-1234.567"));
        byte[] ascii = RecordCodec.of(account, CodePage.ASCII).encode(record);
        String text = new String(ascii, StandardCharsets.ISO_8859_1);
        assertThat(text).startsWith("00000000042Y00000012345O00000000000{");
        byte[] ebcdic = RecordCodec.of(account, CodePage.EBCDIC).encode(record);
        assertThat(HexFormat.of().formatHex(ebcdic, 23, 24)).isEqualTo("d6");
        assertThat(RecordCodec.of(account, CodePage.EBCDIC).decode(ebcdic).getDecimal("ACCT-CURR-BAL"))
                .isEqualTo(new BigDecimal("-1234.56"));
    }

    @Test
    void L2_overflowIsRejectedUnlessTheCallerTruncatesLikeCobol() {
        BigDecimal tooBig = new BigDecimal("12345678901.25");
        DecodedRecord record = DecodedRecord.empty(account).set("ACCT-ID", 1L).set("ACCT-CURR-BAL", tooBig);
        RecordCodec codec = RecordCodec.of(account, CodePage.ASCII);
        assertThatThrownBy(() -> codec.encode(record)).isInstanceOf(CobolDataException.class)
                .hasMessageContaining("ACCOUNT-RECORD.ACCT-CURR-BAL at offset 12");
        record.set("ACCT-CURR-BAL", CobolDecimal.move(tooBig, 10, 2, true));
        assertThat(codec.decode(codec.encode(record)).getDecimal("ACCT-CURR-BAL")).isEqualTo(new BigDecimal("2345678901.25"));
    }

    @Test
    void floatingPointIsRefused() {
        assertThatThrownBy(() -> DecodedRecord.empty(account).set("ACCT-CURR-BAL", 1.5d))
                .isInstanceOf(IllegalArgumentException.class);
    }

    @Test
    void L6_exportRecordsEncodeThroughTheirView() {
        RecordCodec codec = RecordCodec.of(export, CodePage.EBCDIC)
                .withViews(ViewSelector.byField("EXPORT-REC-TYPE", SampleDataRoundTripTest.EXPORT_VIEWS));
        DecodedRecord card = new DecodedRecord(export.name(), java.util.Set.of(), Map.of())
                .set("EXPORT-REC-TYPE", "D")
                .set("EXPORT-SEQUENCE-NUM", 7L)
                .set("EXP-CARD-NUM", "4111111111111111")
                .set("EXP-CARD-ACCT-ID", 12L)
                .set("EXP-CARD-CVV-CD", 999L);
        byte[] bytes = codec.encode(card);
        assertThat(HexFormat.of().formatHex(bytes, 27, 31)).isEqualTo("00000007");
        assertThat(HexFormat.of().formatHex(bytes, 56, 66)).isEqualTo("000000000000000c03e7");
        DecodedRecord back = codec.decode(bytes);
        assertThat(back.view()).containsExactly("EXPORT-CARD-DATA");
        assertThat(back.getLong("EXP-CARD-CVV-CD")).isEqualTo(999L);

        DecodedRecord retagged = new DecodedRecord(back.record(), back.view(), back.values()).set("EXPORT-REC-TYPE", "A");
        assertThatThrownBy(() -> codec.encode(retagged)).isInstanceOf(IllegalArgumentException.class)
                .hasMessageContaining("discriminator selects [EXPORT-ACCOUNT-DATA]");

        byte[] tooLarge = bytes.clone();
        tooLarge[64] = 0x03;
        tooLarge[65] = (byte) 0xE8;
        assertThatThrownBy(() -> codec.decode(tooLarge)).isInstanceOf(CobolDataException.class)
                .hasMessageContaining("EXP-CARD-CVV-CD");
    }

    /** TRANREPT report lines (CVTRA07Y, LRECL 133 on REPTFILE): every 01 record decodes and re-encodes byte for byte. */
    @Test
    void CBTRN03C_reportRecordsRoundTrip() {
        List<RecordLayout> records = CopybookParser.parse(Copybooks.source("CVTRA07Y"));
        assertThat(records).hasSize(7);
        for (CodePage codePage : CodePage.values()) {
            for (RecordLayout layout : records) {
                RecordCodec codec = RecordCodec.of(layout, codePage);
                StringBuilder line = new StringBuilder();
                for (FieldLayout field : layout.fields()) {
                    String fill = field.picture().isNumeric() ? "7" : field.isFiller() ? "-" : "X";
                    line.append(fill.repeat(field.length()));
                }
                assertThat(line).as(layout.name()).hasSize(layout.length());
                byte[] bytes = codePage.encode(line.toString());
                DecodedRecord decoded = codec.decode(bytes);
                assertThat(codec.encode(new DecodedRecord(decoded.record(), decoded.view(), decoded.values())))
                        .as(layout.name() + " " + codePage).isEqualTo(bytes);
            }
        }
        RecordLayout detail = records.stream().filter(r -> r.name().equals("TRANSACTION-DETAIL-REPORT")).findFirst()
                .orElseThrow();
        String text = "0000000000000001" + " " + "00000000001" + " " + "01" + "-" + CobolText.fixedWidth("Purchase", 15)
                + " " + "0001" + "-" + CobolText.fixedWidth("Regular Sales Draft", 29) + " "
                + CobolText.fixedWidth("POS TERM", 10) + "    " + "-  1,234,567.89" + "  ";
        assertThat(text).hasSize(detail.length());
        byte[] bytes = text.getBytes(StandardCharsets.ISO_8859_1);
        RecordCodec codec = RecordCodec.of(detail, CodePage.ASCII);
        DecodedRecord decoded = codec.decode(bytes);
        assertThat(decoded.getString("TRAN-REPORT-AMT")).isEqualTo("-  1,234,567.89");
        assertThat(decoded.getDecimal("TRAN-REPORT-CAT-CD")).isEqualTo(BigDecimal.ONE);
        assertThat(codec.encode(decoded)).isEqualTo(bytes);
    }

    @Test
    void lineSequentialKeepsLengthAndTerminators() {
        byte[] file = "AB  \r\nCD\nEF".getBytes(StandardCharsets.ISO_8859_1);
        List<LineSequentialFile.Line> lines = LineSequentialFile.read(file, 6);
        assertThat(lines).hasSize(3);
        assertThat(new String(lines.get(1).record(), StandardCharsets.ISO_8859_1)).isEqualTo("CD    ");
        assertThat(LineSequentialFile.write(lines)).isEqualTo(file);
        lines.get(1).terminator()[0] = '!';
        assertThat(LineSequentialFile.write(lines)).isEqualTo(file);
        assertThat(LineSequentialFile.write(List.of(LineSequentialFile.Line.of("XY    ".getBytes(StandardCharsets.ISO_8859_1)))))
                .isEqualTo("XY\n".getBytes(StandardCharsets.ISO_8859_1));
        assertThatThrownBy(() -> LineSequentialFile.read("TOO LONG\n".getBytes(StandardCharsets.ISO_8859_1), 4))
                .isInstanceOf(IllegalArgumentException.class);
        assertThatThrownBy(() -> FixedLengthFile.split(new byte[7], 5)).isInstanceOf(IllegalArgumentException.class);
    }
}
