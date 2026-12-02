package com.carddemo.batch.creastmt;

import com.carddemo.common.traceability.CobolSource;
import java.util.Arrays;
import java.util.Comparator;
import java.util.List;

/**
 * CREASTMT {@code STEP010 EXEC PGM=SORT}: {@code SORT FIELDS=(263,16,CH,A,1,16,CH,A)} then
 * {@code OUTREC FIELDS=(1:263,16,17:1,262,279:279,50)} into the 350-byte TRXFL.SEQ. CH keys compare the raw bytes
 * (EBCDIC collation for EBCDIC data, ASCII for the ASCII unloads). The OUTREC builds 328 bytes; DFSORT fills the rest of
 * the LRECL 350 record with blanks (bytes the COSTM01 layout never reads: the tail of TRAN-PROC-TS and the FILLER).
 */
@CobolSource(program = "CREASTMT", paragraph = "STEP010", note = "DFSORT SORT/OUTREC")
public final class CreaStmtSort {

    static final int LRECL = 350;

    private CreaStmtSort() {
    }

    @CobolSource(program = "CREASTMT", paragraph = "STEP010", note = "SORT FIELDS=(263,16,CH,A,1,16,CH,A)")
    public static List<byte[]> sort(List<byte[]> transactions, byte blank) {
        Comparator<byte[]> byCard = (a, b) -> Arrays.compareUnsigned(a, 262, 278, b, 262, 278);
        Comparator<byte[]> byId = (a, b) -> Arrays.compareUnsigned(a, 0, 16, b, 0, 16);
        return transactions.stream().sorted(byCard.thenComparing(byId)).map(r -> outrec(r, blank)).toList();
    }

    @CobolSource(program = "CREASTMT", paragraph = "STEP010", note = "OUTREC FIELDS=(1:263,16,17:1,262,279:279,50)")
    static byte[] outrec(byte[] in, byte blank) {
        byte[] out = new byte[LRECL];
        Arrays.fill(out, blank);
        System.arraycopy(in, 262, out, 0, 16);
        System.arraycopy(in, 0, out, 16, 262);
        System.arraycopy(in, 278, out, 278, 50);
        return out;
    }
}
