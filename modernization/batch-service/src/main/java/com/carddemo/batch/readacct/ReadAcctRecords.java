package com.carddemo.batch.readacct;

import com.carddemo.batch.framework.BatchAbendException;
import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.cobol.PackedDecimal;
import com.carddemo.common.cobol.ZonedDecimal;
import com.carddemo.common.cobol.date.Cobdatft;
import com.carddemo.common.traceability.CobolSource;
import java.io.ByteArrayOutputStream;
import java.math.BigDecimal;
import java.util.Arrays;

/**
 * CBACT01C record building for one ACCTFILE record (CVACT01Y ACCOUNT-RECORD, 300 bytes): the OUT-ACCT-REC (107),
 * ARR-ARRAY-REC (110) and the two VBRC-FILE records (12 and 39 bytes) it writes, in the code page of the input.
 *
 * <p>Two CBACT01C quirks are kept: OUT-ACCT-CURR-CYC-DEBIT is only moved when ACCT-CURR-CYC-DEBIT is zero, so a
 * non-zero debit writes whatever the OUT-ACCT-REC area last held (LOW-VALUES before the first WRITE, as GnuCOBOL
 * allocates the record area); INITIALIZE ARR-ARRAY-REC leaves elements 4 and 5 as unsigned zeros and ARR-FILLER as
 * spaces.
 */
@CobolSource(program = "CBACT01C", note = "READACCT STEP05: one instance per run, it carries the OUT-ACCT-REC area")
public final class ReadAcctRecords {

    public static final int ACCOUNT_LENGTH = 300;
    public static final int OUT_LENGTH = 107;
    public static final int ARRAY_LENGTH = 110;
    public static final int VB1_LENGTH = 12;
    public static final int VB2_LENGTH = 39;

    private static final int MONEY_DIGITS = 12;
    private static final int PACKED_LENGTH = PackedDecimal.length(MONEY_DIGITS);
    private static final BigDecimal DEFAULT_CYC_DEBIT = new BigDecimal("2525.00");

    private final CodePage codePage;
    /** OUT-ACCT-CURR-CYC-DEBIT as the record area last held it. */
    private final byte[] outCycDebit = new byte[PACKED_LENGTH];

    public ReadAcctRecords(CodePage codePage) {
        this.codePage = codePage;
    }

    /** ACCOUNT-RECORD fields CBACT01C moves (CVACT01Y). */
    @CobolSource(program = "CBACT01C", paragraph = "1000-ACCTFILE-GET-NEXT", note = "READ ... INTO ACCOUNT-RECORD")
    record Account(String id, String activeStatus, BigDecimal currBal, BigDecimal creditLimit,
                   BigDecimal cashCreditLimit, String openDate, String expirationDate, String reissueDate,
                   BigDecimal currCycCredit, BigDecimal currCycDebit, String groupId) {
    }

    /** The records 1000-ACCTFILE-GET-NEXT writes for one account. */
    @CobolSource(program = "CBACT01C", paragraph = "1000-ACCTFILE-GET-NEXT",
            note = "OUT-ACCT-REC, ARR-ARRAY-REC, VBRC-REC1, VBRC-REC2")
    public record Output(byte[] out, byte[] array, byte[] vb1, byte[] vb2) {
    }

    @CobolSource(program = "CBACT01C", paragraph = "1000-ACCTFILE-GET-NEXT",
            note = "READ ACCTFILE-FILE INTO ACCOUNT-RECORD, then 1300/1400/1500 and their WRITEs")
    public Output process(byte[] record, long recordNumber) {
        Account account = account(record, recordNumber);
        return new Output(outAcctRecord(account), arrayRecord(account), vbrcRec1(account), vbrcRec2(account));
    }

    private Account account(byte[] record, long recordNumber) {
        if (record.length != ACCOUNT_LENGTH) {
            throw BatchAbendException.cee3abd(999, "CBACT01C", "1000-ACCTFILE-GET-NEXT",
                    "ACCTFILE record " + recordNumber + " is " + record.length + " bytes");
        }
        String text = codePage.decode(record, 0, record.length);
        try {
            return new Account(text.substring(0, 11), text.substring(11, 12), money(text, 12), money(text, 24),
                    money(text, 36), text.substring(48, 58), text.substring(58, 68), text.substring(68, 78),
                    money(text, 78), money(text, 90), text.substring(112, 122));
        } catch (IllegalArgumentException e) {
            // the decoder's message quotes the field: name the record only
            throw BatchAbendException.cee3abd(999, "CBACT01C", "1000-ACCTFILE-GET-NEXT",
                    "ACCTFILE record " + recordNumber + " has an invalid amount");
        }
    }

    private static BigDecimal money(String text, int offset) {
        return ZonedDecimal.decode(text.substring(offset, offset + MONEY_DIGITS), 2, true);
    }

    @CobolSource(program = "CBACT01C", paragraph = "1300-POPUL-ACCT-RECORD")
    byte[] outAcctRecord(Account a) {
        String reissue = Cobdatft.outputDate(Cobdatft.call(Cobdatft.record('2', a.reissueDate(), '2', "")))
                .substring(0, 10);
        if (a.currCycDebit().signum() == 0) {
            PackedDecimal.encode(DEFAULT_CYC_DEBIT, MONEY_DIGITS, 2, true, outCycDebit, 0);
        }
        ByteArrayOutputStream out = new ByteArrayOutputStream(OUT_LENGTH);
        out.writeBytes(codePage.encode(a.id() + a.activeStatus() + zoned(a.currBal().add(new BigDecimal("0.01")))
                + zoned(a.creditLimit())
                + zoned(a.cashCreditLimit()) + a.openDate() + a.expirationDate() + reissue
                + zoned(a.currCycCredit())));
        out.writeBytes(outCycDebit);
        out.writeBytes(codePage.encode(a.groupId()));
        return out.toByteArray();
    }

    @CobolSource(program = "CBACT01C", paragraph = "1400-POPUL-ARRAY-RECORD",
            note = "after INITIALIZE ARR-ARRAY-REC in 1000-ACCTFILE-GET-NEXT")
    byte[] arrayRecord(Account a) {
        ByteArrayOutputStream out = new ByteArrayOutputStream(ARRAY_LENGTH);
        out.writeBytes(codePage.encode(a.id()));
        element(out, zoned(a.currBal()), new BigDecimal("1005.00"));
        element(out, zoned(a.currBal()), new BigDecimal("1525.00"));
        element(out, zoned(new BigDecimal("-1025.00")), new BigDecimal("-2500.00"));
        element(out, "0".repeat(MONEY_DIGITS), BigDecimal.ZERO);
        element(out, "0".repeat(MONEY_DIGITS), BigDecimal.ZERO);
        out.writeBytes(codePage.encode("    "));
        return out.toByteArray();
    }

    private void element(ByteArrayOutputStream out, String currBal, BigDecimal cycDebit) {
        out.writeBytes(codePage.encode(currBal));
        byte[] packed = new byte[PACKED_LENGTH];
        PackedDecimal.encode(cycDebit, MONEY_DIGITS, 2, true, packed, 0);
        out.writeBytes(packed);
    }

    @CobolSource(program = "CBACT01C", paragraph = "1500-POPUL-VBRC-RECORD", note = "VBRC-REC1, written by 1550")
    byte[] vbrcRec1(Account a) {
        return codePage.encode(a.id() + a.activeStatus());
    }

    @CobolSource(program = "CBACT01C", paragraph = "1500-POPUL-VBRC-RECORD", note = "VBRC-REC2, written by 1575")
    byte[] vbrcRec2(Account a) {
        return codePage.encode(a.id() + zoned(a.currBal()) + zoned(a.creditLimit()) + a.reissueDate().substring(0, 4));
    }

    private static String zoned(BigDecimal value) {
        return ZonedDecimal.encode(value, MONEY_DIGITS, 2);
    }

    /** A z/OS RECFM=V record: 4-byte RDW (big-endian length including the RDW, two zero bytes), then the data. */
    @CobolSource(program = "CBACT01C", paragraph = "1550-WRITE-VB1-RECORD", note = "and 1575-WRITE-VB2-RECORD")
    public static byte[] variable(byte[] data) {
        byte[] record = Arrays.copyOf(new byte[] {(byte) ((data.length + 4) >> 8), (byte) (data.length + 4), 0, 0},
                data.length + 4);
        System.arraycopy(data, 0, record, 4, data.length);
        return record;
    }
}
