package com.carddemo.batch.intcalc;

import com.carddemo.batch.framework.BatchAbendException;
import com.carddemo.common.cobol.CobolDecimal;
import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.cobol.ZonedDecimal;
import com.carddemo.common.traceability.CobolSource;
import java.io.ByteArrayOutputStream;
import java.math.BigDecimal;
import java.math.RoundingMode;
import java.time.LocalDateTime;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * CBACT04C main loop over TCATBALF (CVTRA01Y, key order) with XREFFILE (CVACT03Y, by alternate key XREF-ACCT-ID),
 * ACCTFILE (CVACT01Y) and DISCGRP (CVTRA02Y) as keyed lookups; returns the TRANSACT records (CVTRA05Y, 350 bytes) and
 * calls {@link AccountInterestCycles} for each account rewrite.
 *
 * <p>Kept as in the source (docs/migration/business-rules/CBACT04C.md, L20, L21): an account is rewritten only when
 * the next account starts, so the last account in TCATBALF is never rewritten (its transactions are still written); a
 * zero rate writes nothing; a missing account, cross-reference or DEFAULT rate abends U0999.
 */
@CobolSource(program = "CBACT04C")
@CobolSource(program = "CBACT04C", paragraph = "0100-XREFFILE-OPEN", note = "keyed files loaded as lookups")
@CobolSource(program = "CBACT04C", paragraph = "0200-DISCGRP-OPEN")
@CobolSource(program = "CBACT04C", paragraph = "0300-ACCTFILE-OPEN")
public final class Cbact04c {

    public static final String PROGRAM = "CBACT04C";
    public static final int TCATBAL_LENGTH = 50;
    /** TRAN-CAT-KEY: TRANCAT-ACCT-ID 9(11), TRANCAT-TYPE-CD X(02), TRANCAT-CD 9(04). */
    public static final int TCATBAL_KEY_LENGTH = 17;
    public static final int XREF_LENGTH = 50;
    public static final int ACCOUNT_LENGTH = 300;
    public static final int DISCGRP_LENGTH = 50;
    public static final int TRAN_LENGTH = 350;
    static final String DEFAULT_GROUP = "DEFAULT";
    private static final BigDecimal TWELVE_HUNDRED = BigDecimal.valueOf(1200);

    private final CodePage codePage;
    private final String parmDate;
    private final String timestamp;
    private final AccountInterestCycles accounts;
    private final Map<Long, String> accountGroups = new HashMap<>();
    private final Map<Long, String> cardByAccount = new HashMap<>();
    private final Set<Long> duplicateXref = new HashSet<>();
    private final Map<String, BigDecimal> rates = new HashMap<>();

    /**
     * @param parm the JCL EXEC PARM (PARM-DATE X(10), shorter values are space-padded as the record area holds them)
     * @param runTime the run timestamp, resolved once per job instance (Z-GET-DB2-FORMAT-TIMESTAMP)
     */
    public Cbact04c(CodePage codePage, String parm, LocalDateTime runTime, List<byte[]> xref, List<byte[]> acctdata,
                    List<byte[]> discgrp, AccountInterestCycles accounts) {
        this.codePage = codePage;
        this.parmDate = String.format("%-10.10s", parm == null ? "" : parm);
        this.timestamp = db2Timestamp(runTime);
        this.accounts = accounts;
        for (byte[] r : acctdata) {
            accountGroups.put(number(r, 0, 11), text(r, 112, 10));
        }
        // the XREF-ACCT-ID AIX is NONUNIQUEKEY: a keyed READ of a duplicated key returns status 02
        for (byte[] r : xref) {
            long acct = number(r, 25, 11);
            if (cardByAccount.putIfAbsent(acct, text(r, 0, 16)) != null) {
                duplicateXref.add(acct);
            }
        }
        for (byte[] r : discgrp) {
            rates.put(text(r, 0, 16), ZonedDecimal.decode(text(r, 16, 6), 2, true));
        }
    }

    /** The TRANSACT records CBACT04C writes, in order, and how many accounts were rewritten. */
    @CobolSource(program = "CBACT04C", paragraph = "1300-B-WRITE-TX")
    public record Result(byte[] transact, int transactions, int accountsRewritten, int recordsRead) {
    }

    @CobolSource(program = "CBACT04C", paragraph = "1000-TCATBALF-GET-NEXT",
            note = "PERFORM UNTIL END-OF-FILE: account break, 1050/1100/1110, 1200, 1300 when DIS-INT-RATE NOT = 0")
    public Result run(List<byte[]> tcatbal) {
        ByteArrayOutputStream out = new ByteArrayOutputStream();
        int suffix = 0;
        int rewritten = 0;
        boolean first = true;
        long lastAcct = -1;
        String group = null;
        String card = null;
        BigDecimal total = BigDecimal.ZERO.setScale(2);
        for (byte[] r : tcatbal) {
            long acct = number(r, 0, 11);
            if (acct != lastAcct) {
                if (!first) {
                    updateAccount(lastAcct, total);
                    rewritten++;
                }
                first = false;
                total = BigDecimal.ZERO.setScale(2);
                lastAcct = acct;
                group = accountGroup(acct);
                card = xrefCard(acct);
            }
            String typeCd = text(r, 11, 2);
            String catCd = text(r, 13, 4);
            BigDecimal rate = interestRate(group, typeCd, catCd);
            if (rate.signum() != 0) {
                BigDecimal monthly = monthlyInterest(ZonedDecimal.decode(text(r, 17, 11), 2, true), rate);
                total = CobolDecimal.move(total.add(monthly), 9, 2, true);
                suffix = (suffix + 1) % 1_000_000;
                out.writeBytes(transaction(suffix, acct, monthly, card));
            }
        }
        // END-OF-FILE = 'Y' ends the PERFORM UNTIL before its ELSE branch runs: the last account is not rewritten
        return new Result(out.toByteArray(), out.size() / TRAN_LENGTH, rewritten, tcatbal.size());
    }

    /** {@code COMPUTE WS-MONTHLY-INT = (TRAN-CAT-BAL * DIS-INT-RATE) / 1200}: no ROUNDED, S9(09)V99 (L1). */
    @CobolSource(program = "CBACT04C", paragraph = "1300-COMPUTE-INTEREST")
    static BigDecimal monthlyInterest(BigDecimal balance, BigDecimal rate) {
        return CobolDecimal.move(balance.multiply(rate).divide(TWELVE_HUNDRED, 2, RoundingMode.DOWN), 9, 2, true);
    }

    @CobolSource(program = "CBACT04C", paragraph = "1050-UPDATE-ACCOUNT")
    private void updateAccount(long acct, BigDecimal total) {
        BigDecimal stored;
        try {
            stored = accounts.apply(acct, parmDate, total);
        } catch (BatchAbendException e) {
            throw e;
        } catch (RuntimeException e) {
            throw abend("1050-UPDATE-ACCOUNT", "ACCOUNT " + id(acct) + " NOT REWRITTEN: " + e.getMessage(), e);
        }
        // a restart replays the cycle an earlier execution applied: its stored amount must be the one recomputed
        if (stored == null || stored.compareTo(total) != 0) {
            throw abend("1050-UPDATE-ACCOUNT", "ACCOUNT " + id(acct) + " CYCLE STORED WITH " + stored
                    + ", RECOMPUTED " + total, null);
        }
    }

    @CobolSource(program = "CBACT04C", paragraph = "1100-GET-ACCT-DATA")
    private String accountGroup(long acct) {
        String group = accountGroups.get(acct);
        if (group == null) {
            throw abend("1100-GET-ACCT-DATA", "ACCOUNT NOT FOUND: " + id(acct), null);
        }
        return group;
    }

    @CobolSource(program = "CBACT04C", paragraph = "1110-GET-XREF-DATA")
    private String xrefCard(long acct) {
        String card = cardByAccount.get(acct);
        if (card == null) {
            throw abend("1110-GET-XREF-DATA", "ACCOUNT NOT FOUND IN XREF: " + id(acct), null);
        }
        if (duplicateXref.contains(acct)) {
            throw abend("1110-GET-XREF-DATA", "XREFFILE STATUS 02 (several cards) FOR ACCOUNT: " + id(acct), null);
        }
        return card;
    }

    /** DISCGRP by (ACCT-GROUP-ID, type, category); status 23 retries with group DEFAULT (1200-A), which must exist. */
    @CobolSource(program = "CBACT04C", paragraph = "1200-GET-INTEREST-RATE")
    @CobolSource(program = "CBACT04C", paragraph = "1200-A-GET-DEFAULT-INT-RATE")
    private BigDecimal interestRate(String group, String typeCd, String catCd) {
        BigDecimal rate = rates.get(group + typeCd + catCd);
        if (rate != null) {
            return rate;
        }
        rate = rates.get(String.format("%-10s", DEFAULT_GROUP) + typeCd + catCd);
        if (rate == null) {
            throw abend("1200-A-GET-DEFAULT-INT-RATE", "DISCLOSURE GROUP RECORD MISSING: DEFAULT " + typeCd
                    + " " + catCd, null);
        }
        return rate;
    }

    @CobolSource(program = "CBACT04C", paragraph = "1300-B-WRITE-TX")
    private byte[] transaction(int suffix, long acct, BigDecimal amount, String card) {
        StringBuilder r = new StringBuilder(TRAN_LENGTH);
        r.append(parmDate).append(String.format("%06d", suffix));     // TRAN-ID
        r.append("01");                                                // TRAN-TYPE-CD
        r.append("0005");                                              // TRAN-CAT-CD: MOVE '05' to 9(04)
        r.append(String.format("%-10s", "System"));                    // TRAN-SOURCE
        r.append(String.format("%-100s", "Int. for a/c " + id(acct))); // TRAN-DESC
        r.append(ZonedDecimal.encode(amount, 11, 2, true));            // TRAN-AMT
        r.append("000000000");                                         // TRAN-MERCHANT-ID
        r.append(" ".repeat(50 + 50 + 10));                            // TRAN-MERCHANT-NAME, -CITY, -ZIP
        r.append(card);                                                // TRAN-CARD-NUM
        r.append(timestamp).append(timestamp);                         // TRAN-ORIG-TS, TRAN-PROC-TS
        r.append(" ".repeat(20));                                      // FILLER
        return codePage.encode(r.toString());
    }

    /** {@code YYYY-MM-DD-HH.MM.SS.hh0000} from FUNCTION CURRENT-DATE (hundredths, then '0000'). */
    @CobolSource(program = "CBACT04C", paragraph = "Z-GET-DB2-FORMAT-TIMESTAMP")
    static String db2Timestamp(LocalDateTime t) {
        return String.format("%04d-%02d-%02d-%02d.%02d.%02d.%02d0000", t.getYear(), t.getMonthValue(),
                t.getDayOfMonth(), t.getHour(), t.getMinute(), t.getSecond(), t.getNano() / 10_000_000);
    }

    @CobolSource(program = "CBACT04C", paragraph = "9999-ABEND-PROGRAM")
    private static BatchAbendException abend(String paragraph, String message, Throwable cause) {
        return new BatchAbendException(999, PROGRAM, paragraph, message, cause);
    }

    private String text(byte[] r, int offset, int length) {
        return codePage.decode(r, offset, length);
    }

    private long number(byte[] r, int offset, int length) {
        String digits = text(r, offset, length);
        try {
            return Long.parseLong(digits);
        } catch (NumberFormatException e) {
            throw abend("1000-TCATBALF-GET-NEXT", "NON-NUMERIC KEY: " + digits, e);
        }
    }

    private static String id(long acct) {
        return String.format("%011d", acct);
    }
}
