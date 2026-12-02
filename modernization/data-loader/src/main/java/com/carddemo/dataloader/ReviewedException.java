package com.carddemo.dataloader;

import com.carddemo.common.cobol.record.DecodedRecord;
import com.carddemo.common.cobol.record.FieldLayout;
import com.carddemo.common.cobol.record.RecordCodec;
import com.carddemo.common.traceability.NoCobolSource;
import java.io.BufferedReader;
import java.io.IOException;
import java.io.InputStream;
import java.io.InputStreamReader;
import java.io.UncheckedIOException;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * One reviewed byte-identity exception from {@code reviewed-byte-exceptions.tsv}: a copybook field whose bytes the
 * schema deliberately does not keep (decision d-cvv-storage, ADR-0008), so a load followed by an unload writes it as an
 * unset field. The g-roundtrip check here masks these fields and nothing else; the s4.2 golden-set harness masks them
 * on top of its own golden-set masks (prior-work-lessons section 7.4).
 *
 * @param dataset   dataset name ({@link Dataset#name()})
 * @param record    copybook 01-level record
 * @param view      REDEFINES alternative the field belongs to, or {@code -} for the base record
 * @param field     copybook field key
 * @param unloadsAs what the unloader writes, for people
 * @param decision  the decision that made the field an exception
 * @param reason    why
 */
@NoCobolSource(reason = "reviewed byte-identity exceptions of the g-roundtrip and golden-set comparisons")
public record ReviewedException(String dataset, String record, String view, String field, String unloadsAs,
                                String decision, String reason) {

    public static final String RESOURCE = "/com/carddemo/dataloader/reviewed-byte-exceptions.tsv";

    private static final List<ReviewedException> ALL = read();

    public static List<ReviewedException> all() {
        return ALL;
    }

    public static List<ReviewedException> of(String dataset) {
        return ALL.stream().filter(e -> e.dataset.equals(dataset)).toList();
    }

    /** The field in a record decoded in {@code recordView}, or null when the record is in another view. */
    public FieldLayout locate(RecordCodec codec, Set<String> recordView) {
        if (!view.equals("-") && !recordView.contains(view)) {
            return null;
        }
        return codec.layout().field(field, view.equals("-") ? Set.of() : Set.of(view));
    }

    /** The bytes the unloader writes for the field: RecordCodec's encoding of an unset field (zero or spaces). */
    public byte[] unloadedBytes(RecordCodec codec, FieldLayout located) {
        Set<String> encodeView = view.equals("-") ? Set.of() : Set.of(view);
        byte[] unset = codec.encode(new DecodedRecord(codec.layout().name(), encodeView, Map.of()));
        return Arrays.copyOfRange(unset, located.offset(), located.offset() + located.length());
    }

    private static List<ReviewedException> read() {
        try (InputStream in = ReviewedException.class.getResourceAsStream(RESOURCE)) {
            if (in == null) {
                throw new IllegalStateException(RESOURCE + " is missing");
            }
            BufferedReader reader = new BufferedReader(new InputStreamReader(in, StandardCharsets.UTF_8));
            return reader.lines().filter(line -> !line.isBlank() && !line.startsWith("#")).map(line -> {
                String[] cells = line.split("\t", -1);
                if (cells.length != 7) {
                    throw new IllegalStateException(RESOURCE + ": expected 7 tab-separated cells: " + line);
                }
                return new ReviewedException(cells[0], cells[1], cells[2], cells[3], cells[4], cells[5], cells[6]);
            }).toList();
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }
}
