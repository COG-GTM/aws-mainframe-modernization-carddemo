package com.carddemo.dataloader;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.cobol.record.LineSequentialFile;
import java.nio.charset.StandardCharsets;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import org.junit.jupiter.api.Test;

class SourceFormsTest {

    @Test
    void classifiesUniformFormsAndKeepsOtherContentAsText() {
        CodePage e = CodePage.EBCDIC;
        assertThat(SourceForms.classify(new byte[4], 0, 4, e)).isEqualTo(SourceForms.LOW_VALUES);
        assertThat(SourceForms.classify(e.encode("    "), 0, 4, e)).isEqualTo(SourceForms.SPACES);
        assertThat(SourceForms.classify(e.encode("0000"), 0, 4, e)).isEqualTo(SourceForms.ZEROS);
        assertThat(SourceForms.classify(e.encode("0000-00-00"), 0, 10, e)).isEqualTo("=0000-00-00");
        byte[] mixed = e.encode("AB  ");
        mixed[3] = 0;
        String form = SourceForms.classify(mixed, 0, 4, e);
        assertThat(form).startsWith(SourceForms.HEX_BYTES).doesNotContain("\0");
        assertThat(SourceForms.bytes(form, 4, e)).isEqualTo(mixed);
        byte[] lineFeed = {(byte) 0xC1, 0x25};
        assertThat(SourceForms.bytes(SourceForms.classify(lineFeed, 0, 2, e), 2, e)).isEqualTo(lineFeed);
    }

    @Test
    void aRecordKeyedLikeTheDatasetDefaultKeepsItsOwnForm() {
        Map<String, Map<String, String>> observed = new LinkedHashMap<>();
        observed.put("*", Map.of("F", SourceForms.ZEROS));
        observed.put("A", Map.of("F", SourceForms.SPACES));
        observed.put("B", Map.of("F", SourceForms.SPACES));

        SourceForms forms = new SourceForms(SourceForms.compress(observed));

        assertThat(forms.form("*", "F")).isEqualTo(SourceForms.ZEROS);
        assertThat(forms.form("A", "F")).isEqualTo(SourceForms.SPACES);
    }

    @Test
    void loadedContentIsNeverADefaultSoANewRecordDoesNotTakeIt() {
        Map<String, Map<String, String>> observed = new LinkedHashMap<>();
        observed.put("1", Map.of("F", "=PAD"));
        observed.put("2", Map.of("F", "=PAD"));

        SourceForms forms = new SourceForms(SourceForms.compress(observed));

        assertThat(forms.form("1", "F")).isEqualTo("=PAD");
        assertThat(forms.form("2", "F")).isEqualTo("=PAD");
        assertThat(forms.form("3", "F")).isEqualTo(SourceForms.ENCODED);
    }

    @Test
    void formBytesAreTheFieldsBytesInTheCodePage() {
        assertThat(SourceForms.bytes(SourceForms.SPACES, 3, CodePage.EBCDIC)).containsOnly(0x40);
        assertThat(SourceForms.bytes(SourceForms.ZEROS, 3, CodePage.EBCDIC)).containsOnly(0xF0);
        assertThat(SourceForms.bytes(SourceForms.LOW_VALUES, 3, CodePage.ASCII)).containsOnly(0);
        assertThat(SourceForms.bytes("=0000-00-00", 10, CodePage.ASCII))
                .isEqualTo("0000-00-00".getBytes(StandardCharsets.US_ASCII));
    }

    @Test
    void commonestFormBecomesTheDatasetDefaultAndOthersAreOverrides() {
        Map<String, Map<String, String>> observed = new LinkedHashMap<>();
        observed.put("1", Map.of("F", SourceForms.SPACES, "D", SourceForms.ENCODED));
        observed.put("2", Map.of("F", SourceForms.SPACES, "D", SourceForms.LOW_VALUES));
        observed.put("3", Map.of("F", SourceForms.ZEROS, "D", SourceForms.ENCODED));

        List<SourceForms.Form> rows = SourceForms.compress(observed);

        assertThat(rows).containsExactlyInAnyOrder(new SourceForms.Form(SourceForms.DATASET, "F", SourceForms.SPACES),
                new SourceForms.Form("=3", "F", SourceForms.ZEROS), new SourceForms.Form("=2", "D", SourceForms.LOW_VALUES));
        SourceForms forms = new SourceForms(rows);
        assertThat(forms.form("1", "F")).isEqualTo(SourceForms.SPACES);
        assertThat(forms.form("3", "F")).isEqualTo(SourceForms.ZEROS);
        assertThat(forms.form("1", "D")).isEqualTo(SourceForms.ENCODED);
        assertThat(forms.form("2", "D")).isEqualTo(SourceForms.LOW_VALUES);
    }

    @Test
    void asciiFramingRoundTripsLineLengthAndTerminator() {
        byte[] data = "AB  \r\nC\nD   ".getBytes(StandardCharsets.US_ASCII);
        List<LineSequentialFile.Line> lines = LineSequentialFile.read(data, 4);
        Map<String, Map<String, String>> observed = new LinkedHashMap<>();
        for (int i = 0; i < lines.size(); i++) {
            observed.put(Integer.toString(i + 1), SourceForms.framing(lines.get(i)));
        }
        SourceForms forms = new SourceForms(SourceForms.compress(observed));

        List<LineSequentialFile.Line> written = List.of(forms.line(lines.get(0).record(), "1"),
                forms.line(lines.get(1).record(), "2"), forms.line(lines.get(2).record(), "3"));

        assertThat(LineSequentialFile.write(written)).isEqualTo(data);
    }

    @Test
    void reviewedExceptionsAreTheCvvFieldsTheHashedPasswordAndTheTransactFiller() {
        assertThat(ReviewedException.all()).extracting(ReviewedException::dataset, ReviewedException::field)
                .containsExactly(org.assertj.core.groups.Tuple.tuple("AWS.M2.CARDDEMO.CARDDATA.PS", "CARD-CVV-CD"),
                        org.assertj.core.groups.Tuple.tuple("AWS.M2.CARDDEMO.EXPORT.DATA.PS", "EXP-CARD-CVV-CD"),
                        org.assertj.core.groups.Tuple.tuple("AWS.M2.CARDDEMO.CARDDATA.IMPORT", "CARD-CVV-CD"),
                        org.assertj.core.groups.Tuple.tuple("AWS.M2.CARDDEMO.USRSEC.PS", "SEC-USR-PWD"),
                        org.assertj.core.groups.Tuple.tuple("AWS.M2.CARDDEMO.TCATBALF.VSAM.KSDS", "FILLER@28"),
                        org.assertj.core.groups.Tuple.tuple("AWS.M2.CARDDEMO.TRANSACT.VSAM.KSDS", "FILLER@330"));
        List<Dataset> known = new java.util.ArrayList<>(Datasets.ALL);
        known.addAll(Datasets.BATCH_OUTPUTS);
        // CBIMPORT's CARDOUT is a golden-set output DD, not a loaded dataset
        assertThat(ReviewedException.all()).filteredOn(e -> !e.dataset().equals("AWS.M2.CARDDEMO.CARDDATA.IMPORT"))
                .allSatisfy(e -> assertThat(known).extracting(Dataset::name).contains(e.dataset()));
    }
}
