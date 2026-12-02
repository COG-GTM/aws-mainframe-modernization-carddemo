package com.carddemo.batch.cbexport;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.batch.cbimport.ImportRecords;
import com.carddemo.common.cobol.CodePage;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.LocalDateTime;
import java.util.Arrays;
import java.util.HexFormat;
import org.junit.jupiter.api.Test;

/** CBEXPORT then CBIMPORT on the sample records: the CVEXPORT encoding and the INITIALIZE/FILLER rules. */
class ExportImportRecordsTest {

    static final String TS = ExportRecords.timestamp(LocalDateTime.of(2022, 7, 18, 0, 0));

    static byte[] sample(String file, int lrecl) throws Exception {
        Path repo = Path.of("").toAbsolutePath();
        while (!Files.isDirectory(repo.resolve("app/data/ASCII"))) {
            repo = repo.getParent();
        }
        String line = Files.readAllLines(repo.resolve("app/data/ASCII").resolve(file), StandardCharsets.ISO_8859_1)
                .get(0);
        byte[] record = Arrays.copyOf(line.getBytes(StandardCharsets.ISO_8859_1), lrecl);
        Arrays.fill(record, line.length(), lrecl, (byte) ' ');
        return record;
    }

    @Test
    void headerHoldsTypeTimestampBinarySequenceBranchAndRegion() throws Exception {
        byte[] exp = ExportRecords.customer(sample("custdata.txt", 500), TS, 258);
        assertThat(exp).hasSize(500);
        assertThat(new String(exp, 0, 27, StandardCharsets.ISO_8859_1)).isEqualTo("C2022-07-18 00:00:00.00    ");
        assertThat(HexFormat.of().formatHex(exp, 27, 31)).isEqualTo("00000102");
        assertThat(new String(exp, 31, 9, StandardCharsets.ISO_8859_1)).isEqualTo("0001NORTH");
        assertThat(ImportRecords.sequence(exp)).isEqualTo(258);
    }

    @Test
    void customerRoundTripsAndFillerStaysLowValues() throws Exception {
        byte[] cust = sample("custdata.txt", 500);
        byte[] back = ImportRecords.customer(ExportRecords.customer(cust, TS, 1));
        assertThat(Arrays.copyOf(back, 332)).isEqualTo(Arrays.copyOf(cust, 332));
        assertThat(Arrays.copyOfRange(back, 332, 500)).containsOnly((byte) 0);
    }

    @Test
    void accountRoundTrips() throws Exception {
        byte[] acct = sample("acctdata.txt", 300);
        byte[] exp = ExportRecords.account(acct, TS, 2);
        assertThat(exp[40 + 11]).isEqualTo(acct[11]);
        byte[] back = ImportRecords.account(exp);
        assertThat(Arrays.copyOf(back, 122)).isEqualTo(Arrays.copyOf(acct, 122));
        assertThat(Arrays.copyOfRange(back, 122, 300)).containsOnly((byte) 0);
    }

    @Test
    void xrefCardAndTransactionRoundTrip() throws Exception {
        byte[] xref = sample("cardxref.txt", 50);
        assertThat(Arrays.copyOf(ImportRecords.xref(ExportRecords.xref(xref, TS, 3)), 36))
                .isEqualTo(Arrays.copyOf(xref, 36));
        byte[] card = sample("carddata.txt", 150);
        byte[] cardBack = ImportRecords.card(ExportRecords.card(card, TS, 4));
        // CARD-CVV-CD (27-29) is exported and imported as 000 (d-cvv-storage = drop-cvv)
        assertThat(Arrays.copyOf(cardBack, 27)).isEqualTo(Arrays.copyOf(card, 27));
        assertThat(new String(cardBack, 27, 3, java.nio.charset.StandardCharsets.ISO_8859_1)).isEqualTo("000");
        assertThat(Arrays.copyOfRange(cardBack, 30, 91)).isEqualTo(Arrays.copyOfRange(card, 30, 91));
        byte[] tran = sample("dailytran.txt", 350);
        assertThat(Arrays.copyOf(ImportRecords.transaction(ExportRecords.transaction(tran, TS, 5)), 330))
                .isEqualTo(Arrays.copyOf(tran, 330));
    }

    @Test
    void recodeTranslatesDisplayBytesToCp037AndKeepsCompFields() throws Exception {
        byte[][] records = {
            ExportRecords.customer(sample("custdata.txt", 500), TS, 1),
            ExportRecords.account(sample("acctdata.txt", 300), TS, 2),
            ExportRecords.xref(sample("cardxref.txt", 50), TS, 3),
            ExportRecords.transaction(sample("dailytran.txt", 350), TS, 4),
            ExportRecords.card(sample("carddata.txt", 150), TS, 5)};
        for (byte[] ascii : records) {
            byte[] ebcdic = ExportRecords.recode(ascii, CodePage.ASCII, CodePage.EBCDIC);
            assertThat(CodePage.EBCDIC.decode(ebcdic, 0, 27)).isEqualTo(new String(ascii, 0, 27,
                    StandardCharsets.ISO_8859_1));
            assertThat(Arrays.copyOfRange(ebcdic, 27, 31)).isEqualTo(Arrays.copyOfRange(ascii, 27, 31));
            assertThat(ExportRecords.recode(ebcdic, CodePage.EBCDIC, CodePage.ASCII)).isEqualTo(ascii);
        }
        byte[] account = ExportRecords.recode(records[1], CodePage.ASCII, CodePage.EBCDIC);
        assertThat(Arrays.copyOfRange(account, 52, 59)).as("EXP-ACCT-CURR-BAL COMP-3")
                .isEqualTo(Arrays.copyOfRange(records[1], 52, 59));
        assertThat(account[70]).as("overpunched sign of EXP-ACCT-CREDIT-LIMIT, -fsign=EBCDIC")
                .isEqualTo(CodePage.EBCDIC.encode(new String(records[1], 70, 1, StandardCharsets.ISO_8859_1))[0]);
        assertThat(account[70] & 0xF0).isIn(0xC0, 0xD0);
    }
}
