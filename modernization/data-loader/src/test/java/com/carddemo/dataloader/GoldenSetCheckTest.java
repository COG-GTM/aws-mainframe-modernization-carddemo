package com.carddemo.dataloader;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.cobol.record.CopybookParser;
import com.carddemo.common.cobol.record.DecodedRecord;
import com.carddemo.common.cobol.record.RecordCodec;
import com.carddemo.common.testsupport.CarddemoPaths;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.PrintStream;
import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

/** g-harness comparison: bytes, then fields named from the COBOL layout; reviewed exceptions are the only masks. */
class GoldenSetCheckTest {

    private static final Path CBACT01C = CarddemoPaths.find("app/cbl/CBACT01C.cbl");
    private static final Path CVACT02Y = CarddemoPaths.find("app/cpy/CVACT02Y.cpy");

    @TempDir
    Path dir;

    private String report;

    @Test
    void identicalOutputsPass() throws IOException {
        byte[] out = outRecord("194.00");
        write("reference/OUTFILE", out);
        write("actual/OUTFILE", out);

        assertThat(check(spec("OUT\tOUTFILE\tFB\t107\t" + CBACT01C + "\tOUT-ACCT-REC"))).isEqualTo(DataLoaderCli.OK);
        assertThat(report).contains("OK       OUT").contains("bytes identical").contains("g-harness OK: 1 datasets");
    }

    @Test
    void aOneCentDifferenceFailsAndNamesTheField() throws IOException {
        write("reference/OUTFILE", concat(outRecord("194.00"), outRecord("10.00")));
        write("actual/OUTFILE", concat(outRecord("194.00"), outRecord("10.01")));

        assertThat(check(spec("OUT\tOUTFILE\tFB\t107\t" + CBACT01C + "\tOUT-ACCT-REC")))
                .isEqualTo(DataLoaderCli.MISMATCH);
        assertThat(report).contains("record 2: field OUT-ACCT-REC.OUT-ACCT-CURR-BAL (bytes 13-24) expected 10.00, Java 10.01")
                .doesNotContain("record 1:").contains("g-harness MISMATCH: 1 of 1 datasets differ");
    }

    @Test
    void variableRecordsCompareTheirDataUnderEachFraming() throws IOException {
        byte[] vb1 = "00000000001Y".getBytes(StandardCharsets.ISO_8859_1);
        write("reference/VBRCFILE", concat(new byte[] {0, 12, 0, 0}, vb1));
        write("actual/VBRCFILE", concat(new byte[] {0, 16, 0, 0}, vb1));
        Path spec = spec("VB\tVBRCFILE\tVB\t84\t" + CBACT01C + "\tVBRC-REC1,VBRC-REC2");

        assertThat(check(spec)).isEqualTo(DataLoaderCli.OK);
        assertThat(report).contains("bytes identical except record descriptors (GnuCOBOL length vs RDW length+4; record data identical)");

        write("actual/VBRCFILE", concat(new byte[] {0, 16, 0, 0}, "00000000001N".getBytes(StandardCharsets.ISO_8859_1)));
        assertThat(check(spec)).isEqualTo(DataLoaderCli.MISMATCH);
        assertThat(report).contains("field VBRC-REC1.VB1-ACCT-ACTIVE-STATUS (bytes 12-12) text differs")
                .contains("bytes differ").doesNotContain("record data identical");

        write("actual/VBRCFILE", concat(new byte[] {0, 16, 0, 0}, vb1));
        assertThat(check(spec("VB\tVBRCFILE\tVB\t16\t" + CBACT01C + "\tVBRC-REC1,VBRC-REC2")))
                .isEqualTo(DataLoaderCli.OK);
        assertThat(check(spec("VB\tVBRCFILE\tVB\t15\t" + CBACT01C + "\tVBRC-REC1,VBRC-REC2")))
                .isEqualTo(DataLoaderCli.MISMATCH);
        assertThat(report).contains("record at byte 1 is 12 bytes, over LRECL 15 less the 4-byte descriptor");
    }

    @Test
    void lineLengthTerminatorAndRecordCountDifferencesFail() throws IOException {
        write("reference/LS", "AB\nCD\n".getBytes(StandardCharsets.ISO_8859_1));
        write("actual/LS", "AB\r\nCD\nEF\n".getBytes(StandardCharsets.ISO_8859_1));
        Path layout = Files.writeString(dir.resolve("TWO.cpy"), "       01  TWO-REC  PIC X(2).\n");

        assertThat(check(spec("LS\tLS\tLS\t2\t" + layout + "\tTWO-REC"))).isEqualTo(DataLoaderCli.MISMATCH);
        assertThat(report).contains("record 1: line length or terminator differs")
                .contains("reference has 2 records, Java 3");
    }

    @Test
    void anOverlongLineIsReportedAsAMismatch() throws IOException {
        write("reference/LS", "AB\n".getBytes(StandardCharsets.ISO_8859_1));
        write("actual/LS", "ABC\n".getBytes(StandardCharsets.ISO_8859_1));
        Path layout = Files.writeString(dir.resolve("TWO.cpy"), "       01  TWO-REC  PIC X(2).\n");

        assertThat(check(spec("LS\tLS\tLS\t2\t" + layout + "\tTWO-REC"))).isEqualTo(DataLoaderCli.MISMATCH);
        assertThat(report).contains("Java file: line 1 is 3 bytes, LRECL 2 (no record of this file is compared)");
    }

    @Test
    void identifiersAreNotPrintedOnlyAmounts() throws IOException {
        RecordCodec codec = RecordCodec.of(CopybookParser.parse(dataDivision(), "OUT-ACCT-REC"), CodePage.ASCII);
        write("reference/OUTFILE", outRecord("1.00"));
        write("actual/OUTFILE", codec.encode(DecodedRecord.empty(codec.layout()).set("OUT-ACCT-ID", 2L)
                .set("OUT-ACCT-CURR-BAL", new BigDecimal("1.00"))));

        assertThat(check(spec("OUT\tOUTFILE\tFB\t107\t" + CBACT01C + "\tOUT-ACCT-REC")))
                .isEqualTo(DataLoaderCli.MISMATCH);
        assertThat(report).contains("field OUT-ACCT-REC.OUT-ACCT-ID (bytes 1-11) number differs");
    }

    @Test
    void aSpecListingADatasetTwiceIsRejected() throws IOException {
        String row = "OUT\tOUTFILE\tFB\t107\t" + CBACT01C + "\tOUT-ACCT-REC";

        assertThat(check(spec(row + "\n" + row))).isEqualTo(DataLoaderCli.LOAD_FAILED);
        assertThat(check(spec("# nothing"))).isEqualTo(DataLoaderCli.LOAD_FAILED);
        assertThat(check(spec("FB\tOUTFILE\tFB\t0\t" + CBACT01C + "\tOUT-ACCT-REC"))).isEqualTo(DataLoaderCli.LOAD_FAILED);
        assertThat(check(spec("VB\tVBRCFILE\tVB\t4\t" + CBACT01C + "\tVBRC-REC1"))).isEqualTo(DataLoaderCli.LOAD_FAILED);
    }

    @Test
    void aMissingOutputFails() throws IOException {
        write("reference/OUTFILE", outRecord("1.00"));

        assertThat(check(spec("OUT\tOUTFILE\tFB\t107\t" + CBACT01C + "\tOUT-ACCT-REC")))
                .isEqualTo(DataLoaderCli.MISMATCH);
        assertThat(report).contains("Java output OUTFILE is missing");
    }

    /** CARD-CVV-CD is a reviewed exception: masked only when it holds its declared unloaded form (000). */
    @Test
    void reviewedExceptionsAreTheOnlyMask() throws IOException {
        RecordCodec cards = RecordCodec.of(CopybookParser.parse(Files.readString(CVACT02Y, StandardCharsets.ISO_8859_1),
                "CARD-RECORD"), CodePage.ASCII);
        byte[] reference = cards.encode(DecodedRecord.empty(cards.layout()).set("CARD-CVV-CD", 123L)
                .set("CARD-ACTIVE-STATUS", "Y"));
        byte[] masked = cards.encode(DecodedRecord.empty(cards.layout()).set("CARD-ACTIVE-STATUS", "Y"));
        write("reference/carddata.txt", concat(reference, new byte[] {'\n'}));
        write("actual/carddata.txt", concat(masked, new byte[] {'\n'}));
        Path spec = spec("AWS.M2.CARDDEMO.CARDDATA.PS\tcarddata.txt\tLS\t150\t" + CVACT02Y + "\tCARD-RECORD");

        assertThat(check(spec)).isEqualTo(DataLoaderCli.OK);
        assertThat(report).contains("masked (reviewed): {CARD-CVV-CD=1}");

        byte[] wrong = masked.clone();
        int cvv = cards.layout().field("CARD-CVV-CD", java.util.Set.of()).offset();
        wrong[cvv] = '9';
        write("actual/carddata.txt", concat(wrong, new byte[] {'\n'}));
        assertThat(check(spec)).isEqualTo(DataLoaderCli.MISMATCH);
        assertThat(report).contains("reviewed field CARD-CVV-CD is not 000");

        Path other = spec("OTHER.DATASET\tcarddata.txt\tLS\t150\t" + CVACT02Y + "\tCARD-RECORD");
        assertThat(check(other)).isEqualTo(DataLoaderCli.MISMATCH);
        assertThat(report).contains("field CARD-RECORD.CARD-CVV-CD");
    }

    private static byte[] outRecord(String currBal) throws IOException {
        RecordCodec codec = RecordCodec.of(CopybookParser.parse(dataDivision(), "OUT-ACCT-REC"), CodePage.ASCII);
        return codec.encode(DecodedRecord.empty(codec.layout()).set("OUT-ACCT-ID", 1L)
                .set("OUT-ACCT-CURR-BAL", new BigDecimal(currBal)));
    }

    private static String dataDivision() throws IOException {
        String source = Files.readString(CBACT01C, StandardCharsets.ISO_8859_1);
        return source.substring(source.indexOf("DATA DIVISION"), source.indexOf("PROCEDURE DIVISION"));
    }

    private int check(Path spec) {
        ByteArrayOutputStream out = new ByteArrayOutputStream();
        PrintStream print = new PrintStream(out, true, StandardCharsets.UTF_8);
        int code = GoldenSetCheck.run(spec, dir.resolve("reference"), dir.resolve("actual"), print, print);
        report = out.toString(StandardCharsets.UTF_8);
        return code;
    }

    private Path spec(String line) throws IOException {
        return Files.writeString(dir.resolve("spec.tsv"), "# test\n" + line + "\n");
    }

    private void write(String file, byte[] bytes) throws IOException {
        Path path = dir.resolve(file);
        Files.createDirectories(path.getParent());
        Files.write(path, bytes);
    }

    private static byte[] concat(byte[] a, byte[] b) {
        byte[] joined = Arrays.copyOf(a, a.length + b.length);
        System.arraycopy(b, 0, joined, a.length, b.length);
        return joined;
    }
}
