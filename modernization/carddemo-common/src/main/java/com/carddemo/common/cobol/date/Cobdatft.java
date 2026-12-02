package com.carddemo.common.cobol.date;

import com.carddemo.common.cobol.CobolText;
import com.carddemo.common.traceability.CobolSource;

/**
 * Port of the Assembler routine COBDATFT over the 80-byte CODATECN-REC (CODATECN copybook, COCDATFT DSECT):
 * <ul>
 *   <li>CODATECN-TYPE {@code 1} ({@code YYYYMMDD} in) with OUTTYPE other than {@code 2}: writes {@code YYYY-MM-DD}
 *   into the first 10 bytes of CODATECN-0UT-DATE (VALIDIN1).</li>
 *   <li>CODATECN-TYPE {@code 2} ({@code YYYY-MM-DD} in) with OUTTYPE other than {@code 1}: writes {@code YYYYMMDD}
 *   into the first 8 bytes (VALIDIN2).</li>
 *   <li>Anything else: CODATECN-ERROR-MSG = {@code INVALID INPUT} (GOTOERR). Return code is always 0.</li>
 * </ul>
 * Bytes COBDATFT does not write keep the caller's content (CBACT01C relies on that for bytes 9-10). Two HLASM
 * quirks are not reproduced, by assumption: VALIDIN1's {@code CLC COINPDT+4,=C'-'} takes its length from COINPDT
 * (20 bytes, so it compares literal-pool bytes) and is ported as the intended one-byte hyphen test; GOTOERR's
 * {@code MVC COERMSG,=C'INVALID INPUT'} moves 38 bytes from a 13-byte literal and is ported space-padded.
 */
@CobolSource(program = "COBDATFT", note = "Assembler module app/asm/COBDATFT.asm")
@CobolSource(program = "CBACT01C", paragraph = "1300-POPUL-ACCT-RECORD", note = "CALL 'COBDATFT' USING CODATECN-REC")
public final class Cobdatft {

    public static final int RECORD_LENGTH = 80;
    public static final String INVALID_INPUT = "INVALID INPUT";

    private static final int TYPE = 0;
    private static final int INPUT = 1;
    private static final int OUT_TYPE = 21;
    private static final int OUTPUT = 22;
    private static final int ERROR = 42;
    private static final int ERROR_LENGTH = 38;

    private Cobdatft() {
    }

    /** {@code CALL 'COBDATFT' USING CODATECN-REC}: returns the record as COBDATFT leaves it. */
    @CobolSource(program = "COBDATFT")
    public static String call(String codatecnRec) {
        char[] rec = CobolText.fixedWidth(codatecnRec, RECORD_LENGTH).toCharArray();
        char type = rec[TYPE];
        char outType = rec[OUT_TYPE];
        if (type == '1' && rec[INPUT + 4] != '-' && outType != '2') {
            System.arraycopy(rec, INPUT, rec, OUTPUT, 4);
            rec[OUTPUT + 4] = '-';
            System.arraycopy(rec, INPUT + 4, rec, OUTPUT + 5, 2);
            rec[OUTPUT + 7] = '-';
            System.arraycopy(rec, INPUT + 6, rec, OUTPUT + 8, 2);
        } else if (type == '2' && outType != '1') {
            System.arraycopy(rec, INPUT, rec, OUTPUT, 4);
            System.arraycopy(rec, INPUT + 5, rec, OUTPUT + 4, 2);
            System.arraycopy(rec, INPUT + 8, rec, OUTPUT + 6, 2);
        } else {
            CobolText.fixedWidth(INVALID_INPUT, ERROR_LENGTH).getChars(0, ERROR_LENGTH, rec, ERROR);
        }
        return new String(rec);
    }

    /** Builds CODATECN-REC from its parts (each padded/truncated to its PIC), with a blank error message. */
    public static String record(char type, String inputDate, char outType, String outputDate) {
        return type + CobolText.fixedWidth(inputDate, 20) + outType + CobolText.fixedWidth(outputDate, 20)
                + " ".repeat(ERROR_LENGTH);
    }

    public static String outputDate(String codatecnRec) {
        return codatecnRec.substring(OUTPUT, OUTPUT + 20);
    }

    public static String errorMessage(String codatecnRec) {
        return codatecnRec.substring(ERROR, ERROR + ERROR_LENGTH);
    }
}
