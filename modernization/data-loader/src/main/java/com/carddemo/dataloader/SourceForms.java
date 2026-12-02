package com.carddemo.dataloader;

import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.cobol.record.LineSequentialFile;
import com.carddemo.common.traceability.NoCobolSource;
import java.util.Arrays;
import java.util.HexFormat;
import java.util.Collection;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.ArrayList;
import java.util.Map;

/**
 * The {@code <schema>.load_source_form} rows of one dataset: how the source file held what a column cannot (which of
 * blank, zero or LOW-VALUES a NULL came from, FILLER content, a negative zero, ASCII line framing). A record's own row
 * wins over the dataset default ({@link #DATASET}); without either the item is {@link #ENCODED}: written as
 * RecordCodec encodes the column, a line trimmed of trailing spaces and ended by LF.
 */
@NoCobolSource(reason = "copybook-to-schema source forms (rules F, T, D, M) kept for the unloader")
final class SourceForms {

    static final String DATASET = "*";
    /** Stored record keys carry this prefix, so no record key (any text) can be read as {@link #DATASET}. */
    static final String RECORD = "=";
    static final String SOURCE_FORMAT = "SOURCE-FORMAT";
    static final String LINE_LENGTH = "LINE-LENGTH";
    static final String LINE_END = "LINE-END";
    static final String PLACEHOLDER_RECORDS = "PLACEHOLDER-RECORDS";
    static final String ENCODED = "ENCODED";
    static final String SPACES = "SPACES";
    static final String LOW_VALUES = "LOW-VALUES";
    static final String ZEROS = "ZEROS";
    static final String TEXT = "=";
    /** The field's bytes in the load's code page, in hex: content that is not printable text. */
    static final String HEX_BYTES = "X";

    private static final byte[] LF = {'\n'};
    private static final byte[] CRLF = {'\r', '\n'};

    /** One stored row. */
    @NoCobolSource(reason = "load_source_form row")
    record Form(String recordKey, String item, String form) {
    }

    static final SourceForms NONE = new SourceForms(List.of());

    private final Map<String, String> defaults = new HashMap<>();
    private final Map<String, Map<String, String>> byRecord = new HashMap<>();

    SourceForms(Collection<Form> forms) {
        for (Form form : forms) {
            if (form.recordKey().equals(DATASET)) {
                defaults.put(form.item(), form.form());
            } else if (form.recordKey().startsWith(RECORD)) {
                byRecord.computeIfAbsent(form.recordKey().substring(RECORD.length()), k -> new HashMap<>())
                        .put(form.item(), form.form());
            } else {
                throw new IllegalArgumentException("load_source_form record_key without the '" + RECORD + "' prefix");
            }
        }
    }

    /** The form of {@code item} in the record with {@code recordKey}. */
    String form(String recordKey, String item) {
        String form = byRecord.getOrDefault(recordKey, Map.of()).get(item);
        return form != null ? form : defaults.getOrDefault(item, ENCODED);
    }

    /** Field bytes of a form other than {@link #ENCODED}. */
    static byte[] bytes(String form, int length, CodePage codePage) {
        byte[] bytes = new byte[length];
        switch (form) {
            case SPACES -> Arrays.fill(bytes, codePage.space());
            case LOW_VALUES -> Arrays.fill(bytes, (byte) 0);
            case ZEROS -> bytes = codePage.encode("0".repeat(length));
            default -> {
                if (form.startsWith(HEX_BYTES)) {
                    bytes = HexFormat.of().parseHex(form.substring(HEX_BYTES.length()));
                } else if (form.startsWith(TEXT)) {
                    bytes = codePage.encode(form.substring(TEXT.length()));
                }
                if (!(form.startsWith(HEX_BYTES) || form.startsWith(TEXT)) || bytes.length != length) {
                    throw new IllegalArgumentException("a stored source form does not fit a " + length + "-byte field");
                }
            }
        }
        return bytes;
    }

    /** The form of source bytes that differ from the codec's: one of the uniform fills, else the field's text. */
    static String classify(byte[] record, int offset, int length, CodePage codePage) {
        byte[] zero = codePage.encode("0");
        boolean low = true;
        boolean spaces = true;
        boolean zeros = true;
        for (int b = offset; b < offset + length; b++) {
            low &= record[b] == 0;
            spaces &= record[b] == codePage.space();
            zeros &= record[b] == zero[0];
        }
        if (low || spaces || zeros) {
            return low ? LOW_VALUES : spaces ? SPACES : ZEROS;
        }
        String text = codePage.decode(record, offset, length);
        // PostgreSQL text cannot hold x'00', and control bytes need not survive decode/encode (IBM037 x'25'): bytes
        if (text.chars().allMatch(c -> c >= 0x20 && c < 0x7f)
                && Arrays.equals(codePage.encode(text), 0, length, record, offset, offset + length)) {
            return TEXT + text;
        }
        return HEX_BYTES + HexFormat.of().formatHex(record, offset, offset + length);
    }

    /** The two framing items of an ASCII line, {@link #ENCODED} where GnuCOBOL would write it that way. */
    static Map<String, String> framing(LineSequentialFile.Line line) {
        byte[] record = line.record();
        int used = record.length;
        while (used > 0 && record[used - 1] == ' ') {
            used--;
        }
        byte[] end = line.terminator();
        Map<String, String> forms = new LinkedHashMap<>();
        forms.put(LINE_LENGTH, line.physicalLength() <= used ? ENCODED : Integer.toString(line.physicalLength()));
        forms.put(LINE_END, Arrays.equals(end, LF) ? ENCODED : Arrays.equals(end, CRLF) ? "CRLF" : "NONE");
        return forms;
    }

    /** An ASCII line for {@code record}, framed as the source line was. */
    LineSequentialFile.Line line(byte[] record, String recordKey) {
        String length = form(recordKey, LINE_LENGTH);
        byte[] end = switch (form(recordKey, LINE_END)) {
            case ENCODED -> LF;
            case "CRLF" -> CRLF;
            case "NONE" -> new byte[0];
            default -> throw new IllegalArgumentException("unknown " + LINE_END + " form");
        };
        return new LineSequentialFile.Line(record, length.equals(ENCODED) ? 0 : Integer.parseInt(length), end);
    }

    /**
     * The rows to store for the observed forms ({@code recordKey -> item -> form}, only items whose form applies to
     * the record): per item the most common form becomes the dataset default unless it is {@link #ENCODED}, and each
     * record that differs from that default gets its own row. A field's default must be uniform (blank, LOW-VALUES,
     * zeros): a row added after the load has no form of its own and must not take loaded content.
     */
    static List<Form> compress(Map<String, Map<String, String>> observed) {
        Map<String, Map<String, Integer>> counts = new LinkedHashMap<>();
        observed.values().forEach(forms -> forms.forEach((item, form) ->
                counts.computeIfAbsent(item, k -> new LinkedHashMap<>()).merge(form, 1, Integer::sum)));
        Map<String, String> defaults = new HashMap<>();
        List<Form> rows = new ArrayList<>();
        counts.forEach((item, byForm) -> {
            String top = byForm.entrySet().stream()
                    .max(Map.Entry.<String, Integer>comparingByValue()
                            .thenComparing(e -> e.getKey().equals(ENCODED) ? 1 : 0))
                    .orElseThrow().getKey();
            if (!item.equals(LINE_LENGTH) && !item.equals(LINE_END)
                    && !List.of(SPACES, LOW_VALUES, ZEROS).contains(top)) {
                top = ENCODED;
            }
            defaults.put(item, top);
            if (!top.equals(ENCODED)) {
                rows.add(new Form(DATASET, item, top));
            }
        });
        observed.forEach((key, forms) -> forms.forEach((item, form) -> {
            if (!form.equals(defaults.get(item))) {
                rows.add(new Form(RECORD + key, item, form));
            }
        }));
        return rows;
    }
}
