package com.carddemo.batch.tranrept;

import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.cobol.ZonedDecimal;
import com.carddemo.common.traceability.CobolSource;
import java.math.BigDecimal;
import java.util.Arrays;
import java.util.Comparator;
import java.util.List;

/**
 * TRANREPT {@code STEP05R EXEC PGM=SORT} on TRANSACT.BKUP(+1):
 * {@code INCLUDE COND=(TRAN-PROC-DT,GE,PARM-START-DATE,AND,TRAN-PROC-DT,LE,PARM-END-DATE)} with
 * {@code TRAN-PROC-DT,305,10,CH}, then {@code SORT FIELDS=(TRAN-CARD-NUM,A)} with {@code TRAN-CARD-NUM,263,16,ZD}.
 * CH compares the record bytes in their own code page (EBCDIC collation for EBCDIC data); the sort is stable, as
 * DFSORT's {@code EQUALS} keeps equal card numbers in TRANSACT key (transaction id) order.
 */
@CobolSource(program = "TRANREPT", paragraph = "STEP05R", note = "DFSORT INCLUDE/SORT")
public final class TranReptSort {

    private static final int PROC_DT = 304;
    private static final int CARD_NUM = 262;

    private TranReptSort() {
    }

    @CobolSource(program = "TRANREPT", paragraph = "STEP05R", note = "SORT FIELDS=(TRAN-CARD-NUM,A) INCLUDE COND=...")
    public static List<byte[]> sort(List<byte[]> records, String startDate, String endDate, CodePage codePage) {
        byte[] start = codePage.encode(startDate);
        byte[] end = codePage.encode(endDate);
        return records.stream()
                .filter(r -> Arrays.compareUnsigned(r, PROC_DT, PROC_DT + 10, start, 0, 10) >= 0
                        && Arrays.compareUnsigned(r, PROC_DT, PROC_DT + 10, end, 0, 10) <= 0)
                .sorted(Comparator.comparing((byte[] r) -> cardNum(r, codePage)))
                .toList();
    }

    private static BigDecimal cardNum(byte[] record, CodePage codePage) {
        return ZonedDecimal.decode(codePage.decode(record, CARD_NUM, 16), 0, true);
    }
}
