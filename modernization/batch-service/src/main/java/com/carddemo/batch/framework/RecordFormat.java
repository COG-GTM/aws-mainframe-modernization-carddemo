package com.carddemo.batch.framework;

import com.carddemo.common.cobol.record.FixedLengthFile;
import com.carddemo.common.cobol.record.LineSequentialFile;
import com.carddemo.common.traceability.NoCobolSource;
import java.util.List;

/** Record format of a DD (L24): fixed-length blocked (no delimiters) or line sequential. */
@NoCobolSource(reason = "DCB RECFM of a dataset")
public enum RecordFormat {
    /** {@code RECFM=F/FB}: {@code LRECL} bytes per record, no delimiters. */
    FB,
    /** {@code ORGANIZATION IS LINE SEQUENTIAL}: one record per line (the {@code app/data/ASCII} form). */
    LS;

    public List<byte[]> read(byte[] data, int lrecl) {
        return switch (this) {
            case FB -> FixedLengthFile.split(data, lrecl);
            case LS -> LineSequentialFile.read(data, lrecl).stream().map(LineSequentialFile.Line::record).toList();
        };
    }

    /** The bytes one record occupies in a file of this format; FB records must be exactly {@code lrecl} long. */
    public byte[] encode(byte[] record, int lrecl) {
        if (record.length != lrecl) {
            throw new IllegalArgumentException("record is " + record.length + " bytes, LRECL is " + lrecl);
        }
        return switch (this) {
            case FB -> record;
            case LS -> LineSequentialFile.write(List.of(LineSequentialFile.Line.of(record)));
        };
    }
}
