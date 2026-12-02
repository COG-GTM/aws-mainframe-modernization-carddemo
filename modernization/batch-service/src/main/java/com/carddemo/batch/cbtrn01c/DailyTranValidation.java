package com.carddemo.batch.cbtrn01c;

import com.carddemo.batch.framework.BatchAbendException;
import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.traceability.CobolSource;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * CBTRN01C: DISPLAYs each DALYTRAN record and whether its card is in XREFFILE and its account in ACCTFILE. It
 * writes nothing else. Kept quirk: the loop body that sees end of file still runs the lookups, with the last record
 * DALYTRAN-RECORD held (READ ... INTO moves nothing at end of file; before any read it holds spaces).
 */
@CobolSource(program = "CBTRN01C", note = "one instance per run")
public final class DailyTranValidation {

    public static final int DALYTRAN_LENGTH = 350;
    public static final int XREF_LENGTH = 50;
    public static final int ACCOUNT_LENGTH = 300;

    private static final String PROGRAM = "CBTRN01C";

    private final CodePage codePage;
    private final Map<String, byte[]> xref = new HashMap<>();
    private final Map<String, byte[]> accounts = new HashMap<>();
    private final List<String> sysout = new ArrayList<>();

    public DailyTranValidation(CodePage codePage, List<byte[]> xref, List<byte[]> accounts) {
        this.codePage = codePage;
        index("XREFFILE", xref, XREF_LENGTH, 16, this.xref);
        index("ACCTFILE", accounts, ACCOUNT_LENGTH, 11, this.accounts);
    }

    /** MAIN-PARA over the whole DALYTRAN file; returns the SYSOUT lines. */
    @CobolSource(program = PROGRAM, paragraph = "MAIN-PARA")
    public List<String> run(List<byte[]> dalytran) {
        sysout.add("START OF EXECUTION OF PROGRAM CBTRN01C");
        byte[] record = new byte[DALYTRAN_LENGTH];
        Arrays.fill(record, codePage.space());
        long number = 0;
        for (byte[] next : dalytran) {
            number++;
            if (next.length != DALYTRAN_LENGTH) {
                throw BatchAbendException.cee3abd(999, PROGRAM, "1000-DALYTRAN-GET-NEXT",
                        "DALYTRAN record " + number + " is " + next.length + " bytes");
            }
            record = next;
            sysout.add(codePage.decode(record, 0, DALYTRAN_LENGTH));
            lookup(record);
        }
        // the pass that reads end of file
        lookup(record);
        sysout.add("END OF EXECUTION OF PROGRAM CBTRN01C");
        return List.copyOf(sysout);
    }

    private void lookup(byte[] dalytran) {
        String card = text(dalytran, 262, 16);
        byte[] xrefRecord = lookupXref(dalytran);
        if (xrefRecord != null) {
            readAccount(xrefRecord);
        } else {
            sysout.add("CARD NUMBER " + card + " COULD NOT BE VERIFIED. SKIPPING TRANSACTION ID-"
                    + text(dalytran, 0, 16));
        }
    }

    @CobolSource(program = PROGRAM, paragraph = "2000-LOOKUP-XREF")
    private byte[] lookupXref(byte[] dalytran) {
        byte[] record = xref.get(key(dalytran, 262, 16));
        if (record == null) {
            sysout.add("INVALID CARD NUMBER FOR XREF");
            return null;
        }
        sysout.add("SUCCESSFUL READ OF XREF");
        sysout.add("CARD NUMBER: " + text(record, 0, 16));
        sysout.add("ACCOUNT ID : " + text(record, 25, 11));
        sysout.add("CUSTOMER ID: " + text(record, 16, 9));
        return record;
    }

    @CobolSource(program = PROGRAM, paragraph = "3000-READ-ACCOUNT")
    private void readAccount(byte[] xrefRecord) {
        if (accounts.get(key(xrefRecord, 25, 11)) == null) {
            sysout.add("INVALID ACCOUNT NUMBER FOUND");
            sysout.add("ACCOUNT " + text(xrefRecord, 25, 11) + " NOT FOUND");
        } else {
            sysout.add("SUCCESSFUL READ OF ACCOUNT FILE");
        }
    }

    private String text(byte[] record, int offset, int length) {
        return codePage.decode(record, offset, length);
    }

    private static String key(byte[] record, int offset, int length) {
        return new String(record, offset, length, StandardCharsets.ISO_8859_1);
    }

    private static void index(String dd, List<byte[]> records, int lrecl, int keyLength, Map<String, byte[]> into) {
        long number = 0;
        for (byte[] record : records) {
            number++;
            if (record.length != lrecl) {
                throw BatchAbendException.cee3abd(999, PROGRAM, "0000-DALYTRAN-OPEN",
                        dd + " record " + number + " is " + record.length + " bytes, LRECL is " + lrecl);
            }
            into.put(key(record, 0, keyLength), record);
        }
    }
}
