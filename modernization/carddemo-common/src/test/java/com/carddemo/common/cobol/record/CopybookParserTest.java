package com.carddemo.common.cobol.record;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import com.carddemo.common.cobol.Picture;
import java.util.List;
import java.util.Map;
import java.util.Set;
import org.junit.jupiter.api.Test;

class CopybookParserTest {

    @Test
    void dataCopybooksHaveTheirRecordLengths() {
        Map<String, Integer> lengths = Map.ofEntries(
                Map.entry("CVACT01Y/ACCOUNT-RECORD", 300), Map.entry("CVACT02Y/CARD-RECORD", 150),
                Map.entry("CVACT03Y/CARD-XREF-RECORD", 50), Map.entry("CVCUS01Y/CUSTOMER-RECORD", 500),
                Map.entry("CUSTREC/CUSTOMER-RECORD", 500), Map.entry("CVTRA01Y/TRAN-CAT-BAL-RECORD", 50),
                Map.entry("CVTRA02Y/DIS-GROUP-RECORD", 50), Map.entry("CVTRA03Y/TRAN-TYPE-RECORD", 60),
                Map.entry("CVTRA04Y/TRAN-CAT-RECORD", 60), Map.entry("CVTRA05Y/TRAN-RECORD", 350),
                Map.entry("CVTRA06Y/DALYTRAN-RECORD", 350), Map.entry("CSUSR01Y/SEC-USER-DATA", 80),
                Map.entry("CVEXPORT/EXPORT-RECORD", 500), Map.entry("CODATECN/CODATECN-REC", 80),
                Map.entry("COCOM01Y/CARDDEMO-COMMAREA", 160),
                Map.entry("COMEN02Y/CARDDEMO-MAIN-MENU-OPTIONS", 2 + 12 * 46),
                Map.entry("COADM02Y/CARDDEMO-ADMIN-MENU-OPTIONS", 2 + 9 * 45));
        lengths.forEach((name, length) -> {
            String[] parts = name.split("/");
            RecordLayout layout = Copybooks.record(parts[0], parts[1]);
            assertThat(layout.length()).as(name).isEqualTo(length);
            assertThat(layout.fields().stream().mapToInt(FieldLayout::length).sum()).as(name + " base view covers every byte")
                    .isEqualTo(length);
        });
    }

    @Test
    void reportCopybookWithEditedPicturesParses() {
        List<RecordLayout> records = CopybookParser.parse(Copybooks.source("CVTRA07Y"));
        assertThat(records).extracting(RecordLayout::name).contains("TRANSACTION-DETAIL-REPORT", "REPORT-GRAND-TOTALS");
        assertThat(records).allSatisfy(r -> assertThat(r.fields().stream().mapToInt(FieldLayout::length).sum())
                .as(r.name()).isEqualTo(r.length()));
        RecordLayout detail = records.stream().filter(r -> r.name().equals("TRANSACTION-DETAIL-REPORT")).findFirst().orElseThrow();
        byte[] line = RecordCodec.of(detail, com.carddemo.common.cobol.CodePage.ASCII).encode(DecodedRecord.empty(detail));
        assertThat(line).hasSize(detail.length());
        assertThat(detail.field("TRAN-REPORT-AMT", Set.of()).picture().category()).isEqualTo(Picture.Category.NUMERIC_EDITED);
    }

    @Test
    void exportRecordViewsShareTheRecordDataArea() {
        RecordLayout export = Copybooks.record("CVEXPORT", "EXPORT-RECORD");
        assertThat(export.alternatives()).contains("EXPORT-TIMESTAMP-R", "EXPORT-ACCOUNT-DATA", "EXPORT-CUSTOMER-DATA");
        FieldLayout data = export.field("EXPORT-RECORD-DATA", Set.of());
        assertThat(data.offset()).isEqualTo(40);
        assertThat(data.length()).isEqualTo(460);

        List<FieldLayout> account = export.fields(Set.of("EXPORT-ACCOUNT-DATA"));
        FieldLayout balance = export.field("EXP-ACCT-CURR-BAL", Set.of("EXPORT-ACCOUNT-DATA"));
        assertThat(balance.usage()).isEqualTo(Usage.PACKED);
        assertThat(balance.offset()).isEqualTo(52);
        assertThat(balance.length()).isEqualTo(7);
        assertThat(export.field("EXP-ACCT-CURR-CYC-DEBIT", Set.of("EXPORT-ACCOUNT-DATA")).length()).isEqualTo(8);
        assertThat(account).extracting(FieldLayout::key).doesNotContain("EXPORT-RECORD-DATA");
        assertThat(account.stream().mapToInt(FieldLayout::length).sum()).isEqualTo(500);

        List<FieldLayout> customer = export.fields(Set.of("EXPORT-CUSTOMER-DATA", "EXPORT-TIMESTAMP-R"));
        assertThat(customer).extracting(FieldLayout::key).contains("EXPORT-DATE", "EXP-CUST-ADDR-LINE(1)",
                "EXP-CUST-ADDR-LINE(2)", "EXP-CUST-ADDR-LINE(3)", "EXP-CUST-PHONE-NUM(1)", "EXP-CUST-PHONE-NUM(2)");
        assertThat(export.field("EXP-CUST-ADDR-LINE(2)", Set.of("EXPORT-CUSTOMER-DATA")).offset()).isEqualTo(40 + 4 + 75 + 50);
        assertThat(export.field("EXP-CUST-ID", Set.of("EXPORT-CUSTOMER-DATA")).length()).isEqualTo(4);
        assertThatThrownBy(() -> export.fields(Set.of("NOT-A-VIEW"))).isInstanceOf(IllegalArgumentException.class);
    }

    @Test
    void nestedOccursAndRepeatedNamesAreQualified() {
        String source = """
                       01  WS-TABLE.
                           05  WS-ROW OCCURS 2 TIMES.
                               10  WS-CELL PIC S9(3)V9 COMP-3 OCCURS 3.
                           05  WS-A.
                               10  WS-X          PIC X(2).
                           05  WS-B.
                               10  WS-X          PIC X(2).
                           05  WS-VAR.
                               10  WS-LEN        PIC S9(4) COMP.
                               10  WS-CH         PIC X
                                   OCCURS 0 TO 5 TIMES
                                   DEPENDING ON WS-LEN.
                           05  FILLER  PIC X(4) VALUE 'A. B'.
                """;
        RecordLayout layout = CopybookParser.parse(source, "WS-TABLE");
        assertThat(layout.length()).isEqualTo(2 * 3 * 3 + 2 + 2 + 2 + 5 + 4);
        assertThat(layout.fields()).extracting(FieldLayout::key).startsWith("WS-CELL(1,1)", "WS-CELL(1,2)",
                "WS-CELL(1,3)", "WS-CELL(2,1)").contains("WS-X", "WS-X OF WS-B", "WS-CH(5)", "FILLER@29");
        assertThat(layout.field("WS-CELL(2,3)", Set.of()).offset()).isEqualTo(15);
    }

    @Test
    void itemsAfterALongerRedefinesStartAfterIt() {
        String source = """
                       01  R.
                           05  BASE           PIC X(2).
                           05  LONGER REDEFINES BASE PIC X(5).
                           05  NEXT-FIELD     PIC X(3).
                """;
        RecordLayout layout = CopybookParser.parse(source, "R");
        assertThat(layout.length()).isEqualTo(8);
        assertThat(layout.field("NEXT-FIELD", Set.of()).offset()).isEqualTo(5);
        assertThat(layout.fields()).extracting(FieldLayout::key).containsExactly("BASE", "FILLER@2", "NEXT-FIELD");
        assertThatThrownBy(() -> Copybooks.record("CVEXPORT", "EXPORT-RECORD")
                .fields(Set.of("EXPORT-CUSTOMER-DATA", "EXPORT-ACCOUNT-DATA")))
                .hasMessageContaining("both redefine EXPORT-RECORD-DATA");
    }

    @Test
    void picturesParse() {
        Picture balance = Picture.parse("S9(10)V99");
        assertThat(balance.digits()).isEqualTo(12);
        assertThat(balance.scale()).isEqualTo(2);
        assertThat(balance.signed()).isTrue();
        assertThat(Picture.parse("X(10)").displayLength()).isEqualTo(10);
        assertThat(Picture.parse("-ZZZ,ZZZ,ZZZ.ZZ").category()).isEqualTo(Picture.Category.NUMERIC_EDITED);
        assertThat(Picture.parse("-ZZZ,ZZZ,ZZZ.ZZ").displayLength()).isEqualTo(15);
        assertThatThrownBy(() -> Picture.parse("S9(3)P")).isInstanceOf(IllegalArgumentException.class);
        assertThatThrownBy(() -> CopybookParser.parse("       01  R.\n           05  N  PIC S9(4) COMP-5.\n"))
                .hasMessageContaining("COMP-5");
    }
}
