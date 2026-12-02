package com.carddemo.common.cobol.record;

import com.carddemo.common.traceability.NoCobolSource;
import java.util.Arrays;
import java.util.HexFormat;

/** The untouched bytes of a field whose content is not valid for its picture (lenient decoding only). */
@NoCobolSource(reason = "Holder for non-numeric content of a numeric field")
public final class RawBytes {

    private final byte[] bytes;

    public RawBytes(byte[] bytes) {
        this.bytes = bytes.clone();
    }

    public byte[] bytes() {
        return bytes.clone();
    }

    public int length() {
        return bytes.length;
    }

    @Override
    public boolean equals(Object o) {
        return o instanceof RawBytes other && Arrays.equals(bytes, other.bytes);
    }

    @Override
    public int hashCode() {
        return Arrays.hashCode(bytes);
    }

    @Override
    public String toString() {
        return "X'" + HexFormat.of().withUpperCase().formatHex(bytes) + "'";
    }
}
