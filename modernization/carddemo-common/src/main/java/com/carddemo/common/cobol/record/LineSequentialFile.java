package com.carddemo.common.cobol.record;

import com.carddemo.common.traceability.NoCobolSource;
import java.io.ByteArrayOutputStream;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * GnuCOBOL {@code LINE SEQUENTIAL} framing of the ASCII files: one record per line, short lines padded with spaces
 * to LRECL on read. Each {@link Line} remembers its physical length and terminator (LF, CR LF or none) so a file
 * re-writes byte for byte; a new line drops trailing spaces and ends in LF, as GnuCOBOL writes it. ASCII only
 * (L23: EBCDIC line-sequential is invalid).
 */
@NoCobolSource(reason = "GnuCOBOL LINE SEQUENTIAL framing of app/data/ASCII")
public final class LineSequentialFile {

    private static final byte SPACE = ' ';
    private static final byte[] LF = {'\n'};

    private LineSequentialFile() {
    }

    /** One line: the record padded to LRECL, the number of record bytes on disk, and its terminator. */
    @NoCobolSource(reason = "Line framing value")
    public record Line(byte[] record, int physicalLength, byte[] terminator) {

        public Line {
            record = record.clone();
            terminator = terminator.clone();
        }

        @Override
        public byte[] record() {
            return record.clone();
        }

        @Override
        public byte[] terminator() {
            return terminator.clone();
        }

        public static Line of(byte[] record) {
            return new Line(record, 0, LF);
        }

        public Line withRecord(byte[] replacement) {
            return new Line(replacement, physicalLength, terminator);
        }
    }

    public static List<Line> read(byte[] data, int lrecl) {
        List<Line> lines = new ArrayList<>();
        int start = 0;
        while (start < data.length) {
            int newline = start;
            while (newline < data.length && data[newline] != '\n') {
                newline++;
            }
            int end = newline;
            byte[] terminator;
            if (newline == data.length) {
                terminator = new byte[0];
            } else if (end > start && data[end - 1] == '\r') {
                end--;
                terminator = new byte[] {'\r', '\n'};
            } else {
                terminator = LF;
            }
            int length = end - start;
            if (length > lrecl) {
                throw new IllegalArgumentException("line " + (lines.size() + 1) + " is " + length + " bytes, LRECL " + lrecl);
            }
            byte[] record = new byte[lrecl];
            Arrays.fill(record, SPACE);
            System.arraycopy(data, start, record, 0, length);
            lines.add(new Line(record, length, terminator));
            start = newline + 1;
        }
        return lines;
    }

    public static byte[] write(List<Line> lines) {
        ByteArrayOutputStream out = new ByteArrayOutputStream();
        for (Line line : lines) {
            byte[] record = line.record();
            int used = record.length;
            while (used > 0 && record[used - 1] == SPACE) {
                used--;
            }
            out.write(record, 0, Math.max(used, Math.min(line.physicalLength(), record.length)));
            out.writeBytes(line.terminator());
        }
        return out.toByteArray();
    }
}
