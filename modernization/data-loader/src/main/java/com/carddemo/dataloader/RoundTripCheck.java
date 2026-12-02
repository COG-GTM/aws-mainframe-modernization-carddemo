package com.carddemo.dataloader;

import com.carddemo.common.cobol.record.DecodeMode;
import com.carddemo.common.cobol.record.FieldLayout;
import com.carddemo.common.cobol.record.FixedLengthFile;
import com.carddemo.common.cobol.record.LineSequentialFile;
import com.carddemo.common.cobol.record.RecordCodec;
import com.carddemo.common.traceability.NoCobolSource;
import java.io.PrintStream;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;

/**
 * g-roundtrip: compares an unloaded file with its source byte for byte. Only {@link ReviewedException} fields may
 * differ, and only by holding the unset value the unloader writes; framing (ASCII line lengths and terminators) and
 * every other byte must be identical. Differences name the record, offset and field, never the bytes (they may be PII).
 */
@NoCobolSource(reason = "g-roundtrip byte comparison and report")
public final class RoundTripCheck {

    private static final int MAX_DIFFERENCES = 10;

    /**
     * @param excepted    reviewed exception field to the number of records where it masked a difference
     * @param differences unexplained differences (empty when the round trip holds)
     */
    @NoCobolSource(reason = "g-roundtrip result")
    public record Result(String file, int records, long bytes, boolean identical, Map<String, Integer> excepted,
                         List<String> differences) {

        public boolean ok() {
            return differences.isEmpty();
        }
    }

    private RoundTripCheck() {
    }

    public static Result compare(Dataset dataset, RecordCodec codec, SourceFormat format, String file, byte[] source,
                                 byte[] unloaded) {
        int lrecl = codec.layout().length();
        List<String> differences = new ArrayList<>();
        Map<String, Integer> excepted = new TreeMap<>();
        List<LineSequentialFile.Line> from;
        List<LineSequentialFile.Line> to;
        if (source == null) {
            differences.add("source file is missing: nothing to compare with");
            return new Result(file, 0, unloaded.length, false, excepted, differences);
        }
        if (format == SourceFormat.EBCDIC) {
            if (source.length % lrecl != 0 || unloaded.length % lrecl != 0) {
                differences.add("file length is not a multiple of LRECL " + lrecl);
                return new Result(file, 0, unloaded.length, false, excepted, differences);
            }
            from = FixedLengthFile.split(source, lrecl).stream().map(r -> new LineSequentialFile.Line(r, lrecl, new byte[0])).toList();
            to = FixedLengthFile.split(unloaded, lrecl).stream().map(r -> new LineSequentialFile.Line(r, lrecl, new byte[0])).toList();
        } else {
            try {
                from = LineSequentialFile.read(source, lrecl);
                to = LineSequentialFile.read(unloaded, lrecl);
            } catch (IllegalArgumentException e) {
                differences.add("a line is longer than LRECL " + lrecl);
                return new Result(file, 0, unloaded.length, false, excepted, differences);
            }
        }
        if (from.size() != to.size()) {
            differences.add("source has " + from.size() + " records, unloaded " + to.size());
        }
        List<ReviewedException> exceptions = ReviewedException.of(dataset.name());
        for (int i = 0; i < Math.min(from.size(), to.size()) && differences.size() < MAX_DIFFERENCES; i++) {
            LineSequentialFile.Line a = from.get(i);
            LineSequentialFile.Line b = to.get(i);
            int number = i + 1;
            if (a.physicalLength() != b.physicalLength() || !Arrays.equals(a.terminator(), b.terminator())) {
                differences.add("record " + number + ": line length or terminator differs");
            }
            byte[] expected = a.record();
            byte[] actual = b.record();
            Set<String> view = view(codec, expected);
            for (ReviewedException exception : exceptions) {
                FieldLayout field = exception.locate(codec, view);
                if (field == null) {
                    continue;
                }
                int end = field.offset() + field.length();
                byte[] unset = exception.unloadedBytes(codec, field);
                if (!Arrays.equals(actual, field.offset(), end, unset, 0, unset.length)) {
                    differences.add("record " + number + ": reviewed field " + field.key() + " is not unloaded as "
                            + exception.unloadsAs());
                }
                if (!Arrays.equals(actual, field.offset(), end, expected, field.offset(), end)) {
                    excepted.merge(field.key(), 1, Integer::sum);
                }
                System.arraycopy(unset, 0, expected, field.offset(), unset.length);
            }
            int offset = Arrays.mismatch(expected, actual);
            if (offset >= 0) {
                differences.add("record " + number + ": byte " + (offset + 1) + " differs (field "
                        + fieldAt(codec, view, offset) + ")");
            }
        }
        return new Result(file, to.size(), unloaded.length, Arrays.equals(source, unloaded), excepted, differences);
    }

    /** The REDEFINES view {@code record} decodes in (empty if it does not decode). */
    static Set<String> view(RecordCodec codec, byte[] record) {
        try {
            return codec.decode(record, DecodeMode.LENIENT).view();
        } catch (RuntimeException e) {
            return Set.of();
        }
    }

    private static String fieldAt(RecordCodec codec, Set<String> view, int offset) {
        return codec.layout().fields(view).stream()
                .filter(f -> offset >= f.offset() && offset < f.offset() + f.length())
                .map(FieldLayout::key).findFirst().orElse("?");
    }

    public static boolean allOk(List<Result> results) {
        return results.stream().allMatch(Result::ok);
    }

    public static void print(List<Result> results, SourceFormat format, PrintStream out) {
        out.printf("g-roundtrip load -> unload, format %s%n", format);
        out.printf("%-34s %8s %9s %s%n", "DATASET", "RECORDS", "BYTES", "RESULT");
        Map<String, Integer> fields = new TreeMap<>();
        for (Result r : results) {
            String result = !r.ok() ? "MISMATCH" : r.identical() ? "IDENTICAL"
                    : "IDENTICAL except reviewed " + r.excepted().entrySet().stream()
                            .map(e -> e.getKey() + " (" + e.getValue() + " records)").toList();
            out.printf("%-34s %8d %9d %s%n", r.file(), r.records(), r.bytes(), result);
            r.differences().forEach(d -> out.printf("    %s%n", ReconciliationReport.mask(d)));
            fields.putAll(r.excepted());
        }
        out.printf("g-roundtrip %s: %d datasets, every byte identical outside the reviewed exceptions %s%n",
                allOk(results) ? "OK" : "MISMATCH", results.size(), fields.keySet());
    }
}
