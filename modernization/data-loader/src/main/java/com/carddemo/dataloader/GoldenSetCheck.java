package com.carddemo.dataloader;

import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.cobol.record.CopybookParser;
import com.carddemo.common.cobol.record.DecodeMode;
import com.carddemo.common.cobol.record.FieldLayout;
import com.carddemo.common.cobol.record.FixedLengthFile;
import com.carddemo.common.cobol.record.LineSequentialFile;
import com.carddemo.common.cobol.record.RecordCodec;
import com.carddemo.common.cobol.record.RecordLayout;
import com.carddemo.common.cobol.record.ViewSelector;
import com.carddemo.common.traceability.NoCobolSource;
import java.io.IOException;
import java.io.PrintStream;
import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;

/**
 * g-harness (s4.2): compares each batch output dataset the GnuCOBOL reference wrote with the one the Java job wrote,
 * byte for byte and then field by field, decoding both with the record layout read from the COBOL source (never from
 * the Java port). The only masks are {@link ReviewedException#all()}: an accepted difference is a reviewed row of
 * {@code reviewed-byte-exceptions.tsv} with its reason, and the masked field must hold its declared unloaded bytes.
 *
 * <p>SPEC is tab separated, one output dataset per line ({@code #} comments): dataset name, file (relative to both
 * directories), RECFM ({@code FB}, {@code LS} or {@code VB}), LRECL, COBOL source with the record layouts (relative to
 * the repository root above SPEC, else to SPEC's directory) and the 01 record names. A {@code VB} dataset lists one record per length; the reference is
 * framed as GnuCOBOL writes it (2-byte big-endian data length, 2 NULs), the Java output with a z/OS RDW (length
 * includes the 4-byte descriptor). That framing is the only difference allowed: every record's data must match byte
 * for byte and the record counts must agree, so the two files differ only in descriptor length bytes (n vs n+4).
 * Any other differing byte is a mismatch.
 */
@NoCobolSource(reason = "golden-set comparison of GnuCOBOL and Java batch outputs (ADR-0013)")
public final class GoldenSetCheck {

    static final int MAX_DIFFERENCES = 50;

    /** One output dataset of the spec. */
    @NoCobolSource(reason = "golden-set spec line")
    record Output(String dataset, String file, String recfm, int lrecl, Path source, List<String> records) {
    }

    /** The comparison of one output dataset. */
    @NoCobolSource(reason = "golden-set result")
    record Result(Output output, int records, boolean byteIdentical, Map<String, Integer> masked,
                  List<String> differences) {

        boolean ok() {
            return differences.isEmpty();
        }
    }

    private GoldenSetCheck() {
    }

    static int run(Path spec, Path reference, Path actual, PrintStream out, PrintStream err) {
        try {
            List<Result> results = new ArrayList<>();
            for (Output output : read(spec)) {
                results.add(compare(output, file(reference, output.file()), file(actual, output.file())));
            }
            print(results, out);
            return results.stream().allMatch(Result::ok) ? DataLoaderCli.OK : DataLoaderCli.MISMATCH;
        } catch (IOException | IllegalArgumentException e) {
            err.println("data-loader: golden-set check stopped: " + e.getMessage());
            return DataLoaderCli.LOAD_FAILED;
        }
    }

    static List<Output> read(Path spec) throws IOException {
        Path root = repositoryRoot(spec);
        List<Output> outputs = new ArrayList<>();
        for (String line : Files.readAllLines(spec, StandardCharsets.UTF_8)) {
            if (line.isBlank() || line.startsWith("#")) {
                continue;
            }
            String[] c = line.split("\t");
            if (c.length != 6 || !Set.of("FB", "LS", "VB").contains(c[2])) {
                throw new IllegalArgumentException(spec + ": bad line: " + line);
            }
            if (outputs.stream().anyMatch(o -> o.dataset().equals(c[0]) || o.file().equals(c[1]))) {
                throw new IllegalArgumentException(spec + ": dataset or file listed twice: " + line);
            }
            int lrecl = Integer.parseInt(c[3]);
            if (lrecl <= (c[2].equals("VB") ? 4 : 0)) {
                throw new IllegalArgumentException(spec + ": LRECL leaves no room for a record: " + line);
            }
            outputs.add(new Output(c[0], c[1], c[2], lrecl, root.resolve(c[4]),
                    List.of(c[5].split(","))));
        }
        if (outputs.isEmpty()) {
            throw new IllegalArgumentException(spec + " lists no output dataset");
        }
        return outputs;
    }

    private static Path repositoryRoot(Path spec) {
        for (Path dir = spec.toAbsolutePath().getParent(); dir != null; dir = dir.getParent()) {
            if (Files.isDirectory(dir.resolve("app/cpy"))) {
                return dir;
            }
        }
        return spec.toAbsolutePath().getParent();
    }

    private static byte[] file(Path dir, String name) throws IOException {
        Path path = dir.resolve(name);
        return Files.isRegularFile(path) ? Files.readAllBytes(path) : null;
    }

    /** Record layouts from the COBOL source: a program's DATA DIVISION or a copybook. */
    static Map<String, RecordCodec> codecs(Output output) throws IOException {
        String source = Files.readString(output.source(), StandardCharsets.ISO_8859_1);
        String upper = source.toUpperCase(Locale.ROOT);
        int data = upper.indexOf("DATA DIVISION");
        int procedure = upper.indexOf("PROCEDURE DIVISION");
        if (data >= 0 && procedure > data) {
            source = source.substring(source.lastIndexOf('\n', data) + 1, source.lastIndexOf('\n', procedure) + 1);
        }
        // a dataset with REDEFINES views (EXPORT.DATA.PS) decodes each record in its view, as the loader does
        Map<String, String> views = Datasets.ALL.stream()
                .filter(d -> d.name().equals(output.dataset()) && d.work() != null && !d.work().views().isEmpty())
                .map(d -> d.work().views()).findFirst().orElse(Map.of());
        Map<String, RecordCodec> codecs = new LinkedHashMap<>();
        for (String record : output.records()) {
            RecordCodec codec = RecordCodec.of(CopybookParser.parse(source, record), CodePage.ASCII);
            codecs.put(record, views.isEmpty() ? codec
                    : codec.withViews(ViewSelector.byField(DataLoader.VIEW_FIELD, views)));
        }
        return codecs;
    }

    static Result compare(Output output, byte[] reference, byte[] actual) throws IOException {
        List<String> differences = new ArrayList<>();
        Map<String, Integer> masked = new LinkedHashMap<>();
        if (reference == null || actual == null) {
            differences.add((reference == null ? "reference" : "Java") + " output " + output.file() + " is missing");
            return new Result(output, 0, false, masked, differences);
        }
        Map<String, RecordCodec> codecs = codecs(output);
        List<byte[]> expected = new ArrayList<>();
        List<byte[]> got = new ArrayList<>();
        switch (output.recfm()) {
            case "FB" -> {
                for (byte[][] pair : new byte[][][] {{reference}, {actual}}) {
                    if (pair[0].length % output.lrecl() != 0) {
                        differences.add((pair[0] == reference ? "reference" : "Java") + " file is " + pair[0].length
                                + " bytes, not a multiple of LRECL " + output.lrecl());
                    }
                }
                expected.addAll(FixedLengthFile.split(trim(reference, output.lrecl()), output.lrecl()));
                got.addAll(FixedLengthFile.split(trim(actual, output.lrecl()), output.lrecl()));
            }
            case "LS" -> {
                List<LineSequentialFile.Line> a = lines(reference, output.lrecl(), differences, "reference");
                List<LineSequentialFile.Line> b = lines(actual, output.lrecl(), differences, "Java");
                for (int i = 0; i < Math.min(a.size(), b.size()); i++) {
                    if (a.get(i).physicalLength() != b.get(i).physicalLength()
                            || !Arrays.equals(a.get(i).terminator(), b.get(i).terminator())) {
                        differences.add("record " + (i + 1) + ": line length or terminator differs");
                    }
                }
                a.forEach(l -> expected.add(l.record()));
                b.forEach(l -> got.add(l.record()));
            }
            default -> {
                expected.addAll(variable(reference, false, output.lrecl(), differences, "reference"));
                got.addAll(variable(actual, true, output.lrecl(), differences, "Java"));
            }
        }
        if (expected.size() != got.size()) {
            differences.add("reference has " + expected.size() + " records, Java " + got.size());
        }
        for (int i = 0; i < Math.min(expected.size(), got.size()) && differences.size() < MAX_DIFFERENCES; i++) {
            compareRecord(output, codecs, i + 1, expected.get(i), got.get(i), masked, differences);
        }
        // VB: only the descriptor framing (GnuCOBOL n + 2 NULs vs RDW n+4) may differ; record data must be identical
        boolean identical = output.recfm().equals("VB")
                ? expected.size() == got.size() && java.util.stream.IntStream.range(0, got.size())
                        .allMatch(i -> Arrays.equals(expected.get(i), got.get(i)))
                : Arrays.equals(reference, actual);
        return new Result(output, got.size(), identical, masked, differences);
    }

    private static List<LineSequentialFile.Line> lines(byte[] bytes, int lrecl, List<String> differences,
                                                       String side) {
        try {
            return LineSequentialFile.read(bytes, lrecl);
        } catch (IllegalArgumentException e) {
            differences.add(side + " file: " + e.getMessage() + " (no record of this file is compared)");
            return List.of();
        }
    }

    private static byte[] trim(byte[] bytes, int lrecl) {
        return Arrays.copyOf(bytes, bytes.length - bytes.length % lrecl);
    }

    /** Splits a variable-length file: GnuCOBOL framing (data length) or a z/OS RDW (length includes the RDW). */
    static List<byte[]> variable(byte[] bytes, boolean rdw, int lrecl, List<String> differences, String side) {
        List<byte[]> records = new ArrayList<>();
        int at = 0;
        while (at < bytes.length) {
            if (at + 4 > bytes.length || bytes[at + 2] != 0 || bytes[at + 3] != 0) {
                differences.add(side + " file: bad record descriptor at byte " + (at + 1));
                return records;
            }
            int length = ((bytes[at] & 0xFF) << 8 | bytes[at + 1] & 0xFF) - (rdw ? 4 : 0);
            if (length < 0 || at + 4 + length > bytes.length) {
                differences.add(side + " file: record at byte " + (at + 1) + " runs past the end");
                return records;
            }
            // a VB LRECL counts the 4-byte record descriptor
            if (length > lrecl - 4) {
                differences.add(side + " file: record at byte " + (at + 1) + " is " + length
                        + " bytes, over LRECL " + lrecl + " less the 4-byte descriptor");
            }
            records.add(Arrays.copyOfRange(bytes, at + 4, at + 4 + length));
            at += 4 + length;
        }
        return records;
    }

    private static void compareRecord(Output output, Map<String, RecordCodec> codecs, int number, byte[] expected,
                                      byte[] actual, Map<String, Integer> masked, List<String> differences) {
        String where = "record " + number;
        if (expected.length != actual.length) {
            differences.add(where + ": reference record is " + expected.length + " bytes, Java " + actual.length);
            return;
        }
        RecordCodec codec = codecs.values().stream().filter(c -> c.layout().length() == expected.length).findFirst()
                .orElse(null);
        if (codec == null) {
            differences.add(where + ": no record of " + output.records() + " is " + expected.length + " bytes");
            return;
        }
        byte[] want = expected.clone();
        // a row on a REDEFINES view (EXP-CARD-CVV-CD of EXPORT-CARD-DATA) applies to the records in that view
        Set<String> view = RoundTripCheck.view(codec, expected);
        for (ReviewedException exception : ReviewedException.all()) {
            if (!exception.dataset().equals(output.dataset()) || !exception.record().equals(codec.layout().name())) {
                continue;
            }
            FieldLayout field = exception.locate(codec, view);
            if (field == null) {
                continue;
            }
            byte[] unset = exception.unloadedBytes(codec, field);
            int end = field.offset() + field.length();
            if (!Arrays.equals(actual, field.offset(), end, unset, 0, unset.length)) {
                differences.add(where + ": reviewed field " + field.key() + " is not " + exception.unloadsAs());
            }
            if (!Arrays.equals(actual, field.offset(), end, want, field.offset(), end)) {
                masked.merge(field.key(), 1, Integer::sum);
            }
            System.arraycopy(unset, 0, want, field.offset(), unset.length);
        }
        if (Arrays.equals(want, actual)) {
            return;
        }
        RecordLayout layout = codec.layout();
        for (FieldLayout field : layout.fields()) {
            int end = field.offset() + field.length();
            if (!Arrays.equals(want, field.offset(), end, actual, field.offset(), end)) {
                differences.add(where + ": field " + layout.name() + "." + field.key() + " (bytes "
                        + (field.offset() + 1) + "-" + end + ") " + values(codec, field, want, actual));
            }
        }
    }

    /**
     * Amounts (numbers with decimals) are shown decoded; identifiers, other numbers and text are not (they may identify
     * a customer or card), only that they differ. Invalid bytes are never shown.
     */
    private static String values(RecordCodec codec, FieldLayout field, byte[] expected, byte[] actual) {
        if (field.picture() == null || !field.picture().isNumeric()) {
            return "text differs";
        }
        if (field.picture().scale() == 0) {
            return "number differs";
        }
        return "expected " + amount(codec, field, expected) + ", Java " + amount(codec, field, actual);
    }

    private static String amount(RecordCodec codec, FieldLayout field, byte[] record) {
        try {
            Object value = codec.decode(record, DecodeMode.LENIENT).get(field.key());
            return value instanceof BigDecimal d ? d.toPlainString() : "(invalid " + field.usage() + ")";
        } catch (RuntimeException e) {
            return "(invalid " + field.usage() + ")";
        }
    }

    static void print(List<Result> results, PrintStream out) {
        for (Result r : results) {
            out.printf("%-8s %-40s %5d records  bytes %s%s%s%n", r.ok() ? "OK" : "MISMATCH", r.output().dataset(),
                    r.records(), r.byteIdentical() ? "identical" : "differ",
                    r.output().recfm().equals("VB") && r.byteIdentical() ? " except record descriptors (GnuCOBOL length vs RDW length+4; record data identical)" : "",
                    r.masked().isEmpty() ? "" : "  masked (reviewed): " + r.masked());
            r.differences().forEach(d -> out.println("    " + r.output().dataset() + " " + d));
        }
        long failed = results.stream().filter(r -> !r.ok()).count();
        out.println(failed == 0 ? "g-harness OK: " + results.size() + " datasets"
                : "g-harness MISMATCH: " + failed + " of " + results.size() + " datasets differ");
    }
}
