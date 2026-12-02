package com.carddemo.batch.creastmt;

import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.traceability.CobolSource;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * CBSTM03B, the file-access subroutine CBSTM03A calls with {@code LK-M03B-AREA}: {@code M03B-READ} on TRNXFILE and
 * XREFFILE (sequential, key order) and {@code M03B-READ-K} on CUSTFILE (key CUST-ID, 9 bytes) and ACCTFILE
 * (key ACCT-ID, 11 bytes). The KSDS contents are handed over as their unloads, already in key order.
 */
@CobolSource(program = "CBSTM03B")
final class StatementFiles {

    private StatementFiles() {
    }

    /** {@code 1000-TRNXFILE-PROC} / {@code 2000-XREFFILE-PROC}: {@code READ ... NEXT} until status 10. */
    @CobolSource(program = "CBSTM03B", paragraph = "1000-TRNXFILE-PROC", note = "also 2000-XREFFILE-PROC")
    static List<String> sequential(List<byte[]> records, CodePage codePage) {
        return records.stream().map(r -> codePage.decode(r, 0, r.length)).toList();
    }

    /** {@code 3000-CUSTFILE-PROC} / {@code 4000-ACCTFILE-PROC}: {@code READ ... KEY IS} the record key. */
    @CobolSource(program = "CBSTM03B", paragraph = "3000-CUSTFILE-PROC", note = "also 4000-ACCTFILE-PROC")
    static Map<String, String> keyed(List<byte[]> records, CodePage codePage, int keyLength) {
        Map<String, String> byKey = new LinkedHashMap<>();
        for (byte[] record : records) {
            String text = codePage.decode(record, 0, record.length);
            byKey.putIfAbsent(text.substring(0, keyLength), text);
        }
        return byKey;
    }
}
