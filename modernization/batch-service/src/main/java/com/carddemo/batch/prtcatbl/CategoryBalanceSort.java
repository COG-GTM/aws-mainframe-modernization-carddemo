package com.carddemo.batch.prtcatbl;

import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.cobol.ZonedDecimal;
import com.carddemo.common.traceability.CobolSource;
import java.math.BigDecimal;
import java.util.Arrays;
import java.util.Comparator;
import java.util.List;

/**
 * PRTCATBL {@code STEP10R EXEC PGM=SORT} on TCATBALF.BKUP(+1) (CVTRA01Y, LRECL 50) with the SYMNAMES
 * {@code TRANCAT-ACCT-ID,1,11,ZD  TRANCAT-TYPE-CD,12,2,CH  TRANCAT-CD,14,4,ZD  TRAN-CAT-BAL,18,11,ZD}:
 * <pre>
 * SORT FIELDS=(TRANCAT-ACCT-ID,A,TRANCAT-TYPE-CD,A,TRANCAT-CD,A)
 * OUTREC FIELDS=(TRANCAT-ACCT-ID,X,TRANCAT-TYPE-CD,X,TRANCAT-CD,X,TRAN-CAT-BAL,EDIT=(TTTTTTTTT.TT),9X)
 * </pre>
 * ZD keys sort by numeric value, the CH key by its bytes in the data's code page; equal keys keep input (KSDS key)
 * order. The edit mask has no sign position, so a negative balance prints its digits only. The OUTREC is 41 bytes and
 * SORTOUT is LRECL 40: the record is cut to 40, which drops only the last of the 9 trailing blanks.
 */
@CobolSource(program = "PRTCATBL", paragraph = "STEP10R", note = "DFSORT SORT/OUTREC")
public final class CategoryBalanceSort {

    static final int IN_LRECL = 50;
    static final int OUT_LRECL = 40;

    private CategoryBalanceSort() {
    }

    @CobolSource(program = "PRTCATBL", paragraph = "STEP10R",
            note = "SORT FIELDS=(TRANCAT-ACCT-ID,A,TRANCAT-TYPE-CD,A,TRANCAT-CD,A)")
    public static List<byte[]> sort(List<byte[]> balances, CodePage codePage) {
        Comparator<byte[]> order = Comparator.<byte[], BigDecimal>comparing(r -> zd(r, 0, 11, 0, codePage))
                .thenComparing((a, b) -> Arrays.compareUnsigned(a, 11, 13, b, 11, 13))
                .thenComparing(r -> zd(r, 13, 4, 0, codePage));
        return balances.stream().sorted(order).map(r -> outrec(r, codePage)).toList();
    }

    @CobolSource(program = "PRTCATBL", paragraph = "STEP10R",
            note = "OUTREC FIELDS=(...,TRAN-CAT-BAL,EDIT=(TTTTTTTTT.TT),9X)")
    static byte[] outrec(byte[] in, CodePage codePage) {
        String text = codePage.decode(in, 0, IN_LRECL);
        String digits = String.format("%011d", zd(in, 17, 11, 2, codePage).unscaledValue().abs());
        String out = text.substring(0, 11) + " " + text.substring(11, 13) + " " + text.substring(13, 17) + " "
                + digits.substring(0, 9) + "." + digits.substring(9) + " ".repeat(9);
        return codePage.encode(out.substring(0, OUT_LRECL));
    }

    private static BigDecimal zd(byte[] record, int offset, int length, int scale, CodePage codePage) {
        return ZonedDecimal.decode(codePage.decode(record, offset, length), scale, true);
    }
}
