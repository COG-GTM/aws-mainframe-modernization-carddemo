package com.carddemo.batch.utility;

import com.carddemo.batch.framework.RecordFormat;
import com.carddemo.common.traceability.NoCobolSource;
import java.util.Arrays;
import java.util.Comparator;
import java.util.List;

/**
 * A KSDS bound as its unload (line sequential, the s3.4 / GnuCOBOL form): records space-padded to LRECL, as READ INTO
 * pads the record area, and returned in primary-key order (key at offset 0), the order a sequential READ returns.
 */
@NoCobolSource(reason = "KSDS unload read in key order")
public final class KsdsImage {

    private KsdsImage() {
    }

    public static List<byte[]> read(byte[] data, int lrecl, int keyLength) {
        return keyOrder(RecordFormat.LS.read(data, lrecl).stream().map(r -> pad(r, lrecl)).toList(), 0, keyLength);
    }

    public static List<byte[]> keyOrder(List<byte[]> records, int keyOffset, int keyLength) {
        return records.stream().sorted(Comparator.comparing(
                (byte[] r) -> Arrays.copyOfRange(r, keyOffset, keyOffset + keyLength), Arrays::compareUnsigned))
                .toList();
    }

    static byte[] pad(byte[] record, int lrecl) {
        if (record.length >= lrecl) {
            return record;
        }
        byte[] padded = Arrays.copyOf(record, lrecl);
        Arrays.fill(padded, record.length, lrecl, (byte) ' ');
        return padded;
    }
}
