package com.carddemo.common.cobol.record;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.testsupport.CarddemoPaths;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.math.BigDecimal;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import java.util.stream.Stream;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.MethodSource;

/**
 * g-codec: every sample file in app/data/EBCDIC and app/data/ASCII decodes (strictly, by its copybook) and
 * re-encodes byte for byte.
 */
class SampleDataRoundTripTest {

    static final Map<String, String> EXPORT_VIEWS = Map.of(
            "C", "EXPORT-CUSTOMER-DATA", "A", "EXPORT-ACCOUNT-DATA", "X", "EXPORT-CARD-XREF-DATA",
            "T", "EXPORT-TRANSACTION-DATA", "D", "EXPORT-CARD-DATA");

    /** Sample file, copybook, 01 record, code page. */
    record Sample(String file, String copybook, String record, CodePage codePage) {
        @Override
        public String toString() {
            return file;
        }
    }

    static final List<Sample> SAMPLES = List.of(
            new Sample("EBCDIC/AWS.M2.CARDDEMO.ACCDATA.PS", "CVACT01Y", "ACCOUNT-RECORD", CodePage.EBCDIC),
            new Sample("EBCDIC/AWS.M2.CARDDEMO.ACCTDATA.PS", "CVACT01Y", "ACCOUNT-RECORD", CodePage.EBCDIC),
            new Sample("EBCDIC/AWS.M2.CARDDEMO.CARDDATA.PS", "CVACT02Y", "CARD-RECORD", CodePage.EBCDIC),
            new Sample("EBCDIC/AWS.M2.CARDDEMO.CARDXREF.PS", "CVACT03Y", "CARD-XREF-RECORD", CodePage.EBCDIC),
            new Sample("EBCDIC/AWS.M2.CARDDEMO.CUSTDATA.PS", "CVCUS01Y", "CUSTOMER-RECORD", CodePage.EBCDIC),
            new Sample("EBCDIC/AWS.M2.CARDDEMO.DALYTRAN.PS", "CVTRA06Y", "DALYTRAN-RECORD", CodePage.EBCDIC),
            new Sample("EBCDIC/AWS.M2.CARDDEMO.DALYTRAN.PS.INIT", "CVTRA06Y", "DALYTRAN-RECORD", CodePage.EBCDIC),
            new Sample("EBCDIC/AWS.M2.CARDDEMO.DISCGRP.PS", "CVTRA02Y", "DIS-GROUP-RECORD", CodePage.EBCDIC),
            new Sample("EBCDIC/AWS.M2.CARDDEMO.EXPORT.DATA.PS", "CVEXPORT", "EXPORT-RECORD", CodePage.EBCDIC),
            new Sample("EBCDIC/AWS.M2.CARDDEMO.TCATBALF.PS", "CVTRA01Y", "TRAN-CAT-BAL-RECORD", CodePage.EBCDIC),
            new Sample("EBCDIC/AWS.M2.CARDDEMO.TRANCATG.PS", "CVTRA04Y", "TRAN-CAT-RECORD", CodePage.EBCDIC),
            new Sample("EBCDIC/AWS.M2.CARDDEMO.TRANTYPE.PS", "CVTRA03Y", "TRAN-TYPE-RECORD", CodePage.EBCDIC),
            new Sample("EBCDIC/AWS.M2.CARDDEMO.USRSEC.PS", "CSUSR01Y", "SEC-USER-DATA", CodePage.EBCDIC),
            new Sample("ASCII/acctdata.txt", "CVACT01Y", "ACCOUNT-RECORD", CodePage.ASCII),
            new Sample("ASCII/carddata.txt", "CVACT02Y", "CARD-RECORD", CodePage.ASCII),
            new Sample("ASCII/cardxref.txt", "CVACT03Y", "CARD-XREF-RECORD", CodePage.ASCII),
            new Sample("ASCII/custdata.txt", "CVCUS01Y", "CUSTOMER-RECORD", CodePage.ASCII),
            new Sample("ASCII/dailytran.txt", "CVTRA06Y", "DALYTRAN-RECORD", CodePage.ASCII),
            new Sample("ASCII/discgrp.txt", "CVTRA02Y", "DIS-GROUP-RECORD", CodePage.ASCII),
            new Sample("ASCII/tcatbal.txt", "CVTRA01Y", "TRAN-CAT-BAL-RECORD", CodePage.ASCII),
            new Sample("ASCII/trancatg.txt", "CVTRA04Y", "TRAN-CAT-RECORD", CodePage.ASCII),
            new Sample("ASCII/trantype.txt", "CVTRA03Y", "TRAN-TYPE-RECORD", CodePage.ASCII));

    /** L32: DALYTRAN.PS.INIT is one all-LOW-VALUES record, not data; it round-trips only in lenient mode. */
    static final Set<String> NOT_DATA = Set.of("EBCDIC/AWS.M2.CARDDEMO.DALYTRAN.PS.INIT");

    static Stream<Sample> samples() {
        return SAMPLES.stream();
    }

    static Path data(String relative) {
        return CarddemoPaths.find("app/data").resolve(relative);
    }

    static byte[] read(Path path) {
        try {
            return Files.readAllBytes(path);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    static RecordCodec codec(Sample sample) {
        RecordLayout layout = Copybooks.record(sample.copybook(), sample.record());
        RecordCodec codec = RecordCodec.of(layout, sample.codePage());
        return sample.copybook().equals("CVEXPORT")
                ? codec.withViews(ViewSelector.byField("EXPORT-REC-TYPE", EXPORT_VIEWS))
                : codec;
    }

    static List<DecodedRecord> decodeAll(Sample sample, DecodeMode mode) {
        RecordCodec codec = codec(sample);
        byte[] bytes = read(data(sample.file()));
        List<DecodedRecord> records = new ArrayList<>();
        if (sample.codePage() == CodePage.EBCDIC) {
            FixedLengthFile.split(bytes, codec.layout().length()).forEach(r -> records.add(codec.decode(r, mode)));
        } else {
            LineSequentialFile.read(bytes, codec.layout().length()).forEach(l -> records.add(codec.decode(l.record(), mode)));
        }
        return records;
    }

    @ParameterizedTest(name = "{0}")
    @MethodSource("samples")
    void decodesAndReencodesByteIdentically(Sample sample) {
        RecordCodec codec = codec(sample);
        DecodeMode mode = NOT_DATA.contains(sample.file()) ? DecodeMode.LENIENT : DecodeMode.STRICT;
        byte[] original = read(data(sample.file()));
        byte[] reencoded;
        int count;
        if (sample.codePage() == CodePage.EBCDIC) {
            List<byte[]> records = FixedLengthFile.split(original, codec.layout().length());
            List<byte[]> out = new ArrayList<>();
            for (byte[] record : records) {
                DecodedRecord decoded = codec.decode(record, mode);
                out.add(codec.encode(new DecodedRecord(decoded.record(), decoded.view(), decoded.values())));
            }
            reencoded = FixedLengthFile.join(out);
            count = records.size();
        } else {
            List<LineSequentialFile.Line> lines = LineSequentialFile.read(original, codec.layout().length());
            List<LineSequentialFile.Line> out = new ArrayList<>();
            for (LineSequentialFile.Line line : lines) {
                out.add(line.withRecord(codec.encode(codec.decode(line.record(), mode))));
            }
            reencoded = LineSequentialFile.write(out);
            count = lines.size();
        }
        assertThat(count).isPositive();
        assertThat(reencoded).as(sample.file()).isEqualTo(original);
        System.out.printf("g-codec OK  %-40s %-8s %-20s %4d records %7d bytes %s%n", sample.file(), sample.copybook(),
                sample.record(), count, original.length, mode);
    }

    @Test
    void everySampleFileIsCovered() {
        Set<String> onDisk = new TreeSet<>();
        for (String dir : List.of("EBCDIC", "ASCII")) {
            try (Stream<Path> files = Files.list(data(dir))) {
                files.filter(p -> !p.getFileName().toString().startsWith("."))
                        .forEach(p -> onDisk.add(dir + "/" + p.getFileName()));
            } catch (IOException e) {
                throw new UncheckedIOException(e);
            }
        }
        assertThat(SAMPLES.stream().map(Sample::file).toList()).containsExactlyInAnyOrderElementsOf(onDisk);
    }

    @Test
    void initRecordIsNotNumericUnderStrictDecoding() {
        Sample init = SAMPLES.stream().filter(s -> NOT_DATA.contains(s.file())).findFirst().orElseThrow();
        assertThatThrownBy(() -> decodeAll(init, DecodeMode.STRICT)).isInstanceOf(CobolDataException.class)
                .hasMessageContaining("DALYTRAN-RECORD.DALYTRAN-CAT-CD");
        DecodedRecord lenient = decodeAll(init, DecodeMode.LENIENT).get(0);
        assertThat(lenient.get("DALYTRAN-AMT")).isEqualTo(new RawBytes(new byte[11]));
    }

    /** The EBCDIC and ASCII copies hold the same records, except the two known sample-data differences (L32). */
    @Test
    void ebcdicAndAsciiCopiesDecodeToTheSameValues() {
        Map<String, String> pairs = Map.of(
                "EBCDIC/AWS.M2.CARDDEMO.ACCTDATA.PS", "ASCII/acctdata.txt",
                "EBCDIC/AWS.M2.CARDDEMO.CARDDATA.PS", "ASCII/carddata.txt",
                "EBCDIC/AWS.M2.CARDDEMO.CARDXREF.PS", "ASCII/cardxref.txt",
                "EBCDIC/AWS.M2.CARDDEMO.CUSTDATA.PS", "ASCII/custdata.txt",
                "EBCDIC/AWS.M2.CARDDEMO.DALYTRAN.PS", "ASCII/dailytran.txt",
                "EBCDIC/AWS.M2.CARDDEMO.DISCGRP.PS", "ASCII/discgrp.txt",
                "EBCDIC/AWS.M2.CARDDEMO.TCATBALF.PS", "ASCII/tcatbal.txt",
                "EBCDIC/AWS.M2.CARDDEMO.TRANCATG.PS", "ASCII/trancatg.txt",
                "EBCDIC/AWS.M2.CARDDEMO.TRANTYPE.PS", "ASCII/trantype.txt");
        List<String> differences = new ArrayList<>();
        pairs.forEach((ebcdic, ascii) -> {
            List<DecodedRecord> left = decodeAll(sample(ebcdic), DecodeMode.STRICT);
            List<DecodedRecord> right = decodeAll(sample(ascii), DecodeMode.STRICT);
            assertThat(left).as(ebcdic).hasSameSizeAs(right);
            for (int i = 0; i < left.size(); i++) {
                for (String key : left.get(i).values().keySet()) {
                    if (key.startsWith("FILLER@")) {
                        continue;
                    }
                    if (!left.get(i).get(key).equals(right.get(i).get(key))) {
                        differences.add(ascii + " record " + (i + 1) + " " + key);
                    }
                }
            }
        });
        assertThat(differences).containsExactlyInAnyOrder(
                "ASCII/acctdata.txt record 49 ACCT-ADDR-ZIP",
                "ASCII/discgrp.txt record 34 DIS-INT-RATE");
    }

    @Test
    void L4_firstAccountBalanceIsPositiveOverpunch() {
        DecodedRecord first = decodeAll(sample("ASCII/acctdata.txt"), DecodeMode.STRICT).get(0);
        assertThat(first.getLong("ACCT-ID")).isEqualTo(1L);
        assertThat(first.getDecimal("ACCT-CURR-BAL")).isEqualTo(new BigDecimal("194.00"));
        DecodedRecord ebcdic = decodeAll(sample("EBCDIC/AWS.M2.CARDDEMO.ACCTDATA.PS"), DecodeMode.STRICT).get(0);
        assertThat(ebcdic.getDecimal("ACCT-CURR-BAL")).isEqualTo(new BigDecimal("194.00"));
    }

    @Test
    void exportFileUsesTheRedefinesViewOfEachRecordType() {
        List<DecodedRecord> export = decodeAll(sample("EBCDIC/AWS.M2.CARDDEMO.EXPORT.DATA.PS"), DecodeMode.STRICT);
        assertThat(export).hasSize(500);
        DecodedRecord account = export.stream().filter(r -> "A".equals(r.getString("EXPORT-REC-TYPE"))).findFirst()
                .orElseThrow();
        assertThat(account.view()).containsExactly("EXPORT-ACCOUNT-DATA");
        assertThat(account.getDecimal("EXP-ACCT-ID")).isPositive();
        assertThat(account.getDecimal("EXP-ACCT-CURR-BAL").scale()).isEqualTo(2);
        DecodedRecord customer = export.stream().filter(r -> "C".equals(r.getString("EXPORT-REC-TYPE"))).findFirst()
                .orElseThrow();
        assertThat(customer.values()).containsKeys("EXP-CUST-ADDR-LINE(1)", "EXP-CUST-ADDR-LINE(3)",
                "EXP-CUST-PHONE-NUM(2)", "EXP-CUST-ID", "EXP-CUST-FICO-CREDIT-SCORE");
        assertThat(customer.getDecimal("EXP-CUST-ID")).isEqualTo(BigDecimal.ONE);
    }

    static Sample sample(String file) {
        return SAMPLES.stream().filter(s -> s.file().equals(file)).findFirst().orElseThrow();
    }
}
