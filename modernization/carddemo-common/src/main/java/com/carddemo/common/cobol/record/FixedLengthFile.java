package com.carddemo.common.cobol.record;

import com.carddemo.common.traceability.NoCobolSource;
import java.io.ByteArrayOutputStream;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/** {@code RECFM=F} sequential data: records of exactly LRECL bytes, no delimiters (app/data/EBCDIC). */
@NoCobolSource(reason = "z/OS fixed-length record framing")
public final class FixedLengthFile {

    private FixedLengthFile() {
    }

    public static List<byte[]> split(byte[] data, int lrecl) {
        if (lrecl < 1 || data.length % lrecl != 0) {
            throw new IllegalArgumentException(data.length + " bytes is not a whole number of " + lrecl + "-byte records");
        }
        List<byte[]> records = new ArrayList<>(data.length / lrecl);
        for (int offset = 0; offset < data.length; offset += lrecl) {
            records.add(Arrays.copyOfRange(data, offset, offset + lrecl));
        }
        return records;
    }

    public static byte[] join(List<byte[]> records) {
        ByteArrayOutputStream out = new ByteArrayOutputStream();
        records.forEach(out::writeBytes);
        return out.toByteArray();
    }
}
