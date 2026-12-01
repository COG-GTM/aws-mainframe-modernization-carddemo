package com.aws.carddemo.seed;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.Charset;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import org.springframework.core.io.Resource;

/**
 * Reads the records of a sequential data set. EBCDIC unloads are decoded with code page IBM-037,
 * which maps zoned-decimal sign nibbles (x'C0'-x'C9', x'D0'-x'D9') to the same overpunch characters
 * ({, A-I, }, J-R) used in the ASCII extracts, so both formats share one parser.
 * COMP-3 fields would need nibble decoding, but none of the CardDemo VSAM layouts use them.
 */
public final class RecordFileReader {

    public static final Charset EBCDIC = Charset.forName("IBM037");

    private RecordFileReader() {
    }

    public static List<String> read(Resource resource, RecordFormat format, int recordLength) throws IOException {
        try (InputStream in = resource.getInputStream()) {
            byte[] bytes = in.readAllBytes();
            List<String> records = new ArrayList<>();
            if (format == RecordFormat.EBCDIC) {
                for (int off = 0; off + recordLength <= bytes.length; off += recordLength) {
                    records.add(new String(bytes, off, recordLength, EBCDIC));
                }
            } else {
                for (String line : new String(bytes, StandardCharsets.UTF_8).split("\n")) {
                    String l = line.endsWith("\r") ? line.substring(0, line.length() - 1) : line;
                    if (!l.isBlank()) {
                        records.add(l);
                    }
                }
            }
            return records;
        }
    }
}
