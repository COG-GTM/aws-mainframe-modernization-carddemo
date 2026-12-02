package com.carddemo.batch.tranrept;

import com.carddemo.batch.framework.BatchAbendException;
import com.carddemo.common.cobol.CobolDecimal;
import com.carddemo.common.cobol.ZonedDecimal;
import com.carddemo.common.traceability.CobolSource;
import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * CBTRN03C: the daily transaction detail report (CVTRA07Y, 133-byte records) over the sorted TRANFILE for the
 * DATEPARM range. Records are handled as decoded single-byte strings, so every offset is a byte offset.
 * <p>Source defects reproduced for parity (prior-work-lessons):
 * <ul>
 * <li>a record outside the date range hits {@code NEXT SENTENCE}, which leaves the {@code PERFORM UNTIL}: the
 *     report ends there without page or grand totals;</li>
 * <li>the last card's account total is never written;</li>
 * <li>at end of file the last record's amount is added again to the page (and so the grand) total;</li>
 * <li>{@code WS-PAGE-TOTAL}/{@code WS-ACCOUNT-TOTAL}/{@code WS-GRAND-TOTAL} are {@code S9(09)V99} and drop
 *     high-order digits on overflow.</li>
 * </ul>
 */
@CobolSource(program = "CBTRN03C")
public final class TransactionReport {

    static final int TRAN_LRECL = 350;
    static final int REPORT_LRECL = 133;
    static final int PAGE_SIZE = 20;
    private static final String DETAIL_AMOUNT = "-ZZZ,ZZZ,ZZZ.ZZ";
    private static final String TOTAL_AMOUNT = "+ZZZ,ZZZ,ZZZ.ZZ";

    private final Map<String, String> xref;
    private final Map<String, String> tranTypes;
    private final Map<String, String> tranCategories;
    private final List<String> report = new ArrayList<>();
    private BigDecimal pageTotal = BigDecimal.ZERO.setScale(2);
    private BigDecimal accountTotal = BigDecimal.ZERO.setScale(2);
    private BigDecimal grandTotal = BigDecimal.ZERO.setScale(2);
    private int lineCounter;
    private boolean firstTime = true;
    private String startDate;
    private String endDate;

    /**
     * @param xref           CARDXREF records keyed by {@code XREF-CARD-NUM}
     * @param tranTypes      TRANTYPE records keyed by {@code TRAN-TYPE}
     * @param tranCategories TRANCATG records keyed by {@code TRAN-TYPE-CD + TRAN-CAT-CD}
     */
    public TransactionReport(Map<String, String> xref, Map<String, String> tranTypes,
                             Map<String, String> tranCategories) {
        this.xref = xref;
        this.tranTypes = tranTypes;
        this.tranCategories = tranCategories;
    }

    /**
     * Main procedure: {@code 0550-DATEPARM-READ}, then the {@code PERFORM UNTIL END-OF-FILE = 'Y'} loop.
     *
     * @param dateParm the 80-byte DATEPARM record, or {@code null} at end of file (no report lines then)
     * @return the report lines, each exactly 133 characters
     */
    @CobolSource(program = "CBTRN03C", note = "PROCEDURE DIVISION main loop")
    public List<String> run(String dateParm, List<String> tranFile) {
        if (dateParm == null) {
            return report;
        }
        startDate = dateParm.substring(0, 10);
        endDate = dateParm.substring(11, 21);
        // TRAN-RECORD before the first READ: X fields spaces, numeric fields zero.
        String record = " ".repeat(18) + "0000" + " ".repeat(110) + "00000000000" + "000000000"
                + " ".repeat(TRAN_LRECL - 152);
        int next = 0;
        boolean endOfFile = false;
        while (!endOfFile) {
            // 1000-TRANFILE-GET-NEXT: at end of file TRAN-RECORD keeps the last record read.
            if (next < tranFile.size()) {
                record = tranFile.get(next++);
            } else {
                endOfFile = true;
            }
            String procDate = record.substring(304, 314);
            if (procDate.compareTo(startDate) < 0 || procDate.compareTo(endDate) > 0) {
                break;
            }
            if (!endOfFile) {
                processTransaction(record);
            } else {
                BigDecimal amount = amount(record);
                pageTotal = add(pageTotal, amount);
                accountTotal = add(accountTotal, amount);
                writePageTotals();
                writeGrandTotals();
            }
        }
        return report;
    }

    private String currentCard = " ".repeat(16);
    private String currentXref;

    private void processTransaction(String record) {
        String cardNum = record.substring(262, 278);
        if (!cardNum.equals(currentCard)) {
            if (!firstTime) {
                writeAccountTotals();
            }
            currentCard = cardNum;
            currentXref = lookupXref(cardNum);
        }
        String typeCd = record.substring(16, 18);
        String typeRecord = lookupTranType(typeCd);
        String catRecord = lookupTranCategory(typeCd + record.substring(18, 22));
        writeTransactionReport(record, typeRecord, catRecord);
    }

    @CobolSource(program = "CBTRN03C", paragraph = "1500-A-LOOKUP-XREF")
    String lookupXref(String cardNum) {
        String found = xref.get(cardNum);
        if (found == null) {
            throw BatchAbendException.cee3abd(999, "CBTRN03C", "1500-A-LOOKUP-XREF",
                    "INVALID CARD NUMBER : " + cardNum);
        }
        return found;
    }

    @CobolSource(program = "CBTRN03C", paragraph = "1500-B-LOOKUP-TRANTYPE")
    String lookupTranType(String typeCd) {
        String found = tranTypes.get(typeCd);
        if (found == null) {
            throw BatchAbendException.cee3abd(999, "CBTRN03C", "1500-B-LOOKUP-TRANTYPE",
                    "INVALID TRANSACTION TYPE : " + typeCd);
        }
        return found;
    }

    @CobolSource(program = "CBTRN03C", paragraph = "1500-C-LOOKUP-TRANCATG")
    String lookupTranCategory(String key) {
        String found = tranCategories.get(key);
        if (found == null) {
            throw BatchAbendException.cee3abd(999, "CBTRN03C", "1500-C-LOOKUP-TRANCATG",
                    "INVALID TRAN CATG KEY : " + key);
        }
        return found;
    }

    @CobolSource(program = "CBTRN03C", paragraph = "1100-WRITE-TRANSACTION-REPORT")
    void writeTransactionReport(String record, String typeRecord, String catRecord) {
        if (firstTime) {
            firstTime = false;
            writeHeaders();
        }
        if (lineCounter % PAGE_SIZE == 0) {
            writePageTotals();
            writeHeaders();
        }
        BigDecimal amount = amount(record);
        pageTotal = add(pageTotal, amount);
        accountTotal = add(accountTotal, amount);
        writeDetail(record, typeRecord, catRecord, amount);
    }

    @CobolSource(program = "CBTRN03C", paragraph = "1110-WRITE-PAGE-TOTALS")
    void writePageTotals() {
        write(pad("Page Total", 11) + ".".repeat(86) + edit(pageTotal, TOTAL_AMOUNT));
        grandTotal = add(grandTotal, pageTotal);
        pageTotal = BigDecimal.ZERO.setScale(2);
        lineCounter++;
        write("-".repeat(REPORT_LRECL));
        lineCounter++;
    }

    @CobolSource(program = "CBTRN03C", paragraph = "1120-WRITE-ACCOUNT-TOTALS")
    void writeAccountTotals() {
        write(pad("Account Total", 13) + ".".repeat(84) + edit(accountTotal, TOTAL_AMOUNT));
        accountTotal = BigDecimal.ZERO.setScale(2);
        lineCounter++;
        write("-".repeat(REPORT_LRECL));
        lineCounter++;
    }

    @CobolSource(program = "CBTRN03C", paragraph = "1110-WRITE-GRAND-TOTALS")
    void writeGrandTotals() {
        write(pad("Grand Total", 11) + ".".repeat(86) + edit(grandTotal, TOTAL_AMOUNT));
    }

    @CobolSource(program = "CBTRN03C", paragraph = "1120-WRITE-HEADERS")
    void writeHeaders() {
        write(pad("DALYREPT", 38) + pad("Daily Transaction Report", 41) + "Date Range: " + startDate + " to "
                + endDate);
        lineCounter++;
        write("");
        lineCounter++;
        write(pad("Transaction ID", 17) + pad("Account ID", 12) + pad("Transaction Type", 19)
                + pad("Tran Category", 35) + pad("Tran Source", 14) + " " + "        Amount");
        lineCounter++;
        write("-".repeat(REPORT_LRECL));
        lineCounter++;
    }

    @CobolSource(program = "CBTRN03C", paragraph = "1120-WRITE-DETAIL")
    void writeDetail(String record, String typeRecord, String catRecord, BigDecimal amount) {
        write(record.substring(0, 16) + " " + currentXref.substring(25, 36) + " " + record.substring(16, 18) + "-"
                + typeRecord.substring(2, 17) + " " + record.substring(18, 22) + "-" + catRecord.substring(6, 35)
                + " " + record.substring(22, 32) + "    " + edit(amount, DETAIL_AMOUNT) + "  ");
        lineCounter++;
    }

    private void write(String line) {
        report.add(pad(line, REPORT_LRECL));
    }

    private static BigDecimal amount(String record) {
        return ZonedDecimal.decode(record.substring(132, 143), 2, true);
    }

    /** {@code ADD ... TO} an {@code S9(09)V99} total without {@code ON SIZE ERROR}. */
    private static BigDecimal add(BigDecimal total, BigDecimal amount) {
        return CobolDecimal.move(total.add(amount), 9, 2, true);
    }

    static String pad(String text, int width) {
        return text.length() >= width ? text.substring(0, width) : text + " ".repeat(width - text.length());
    }

    /**
     * MOVE to a numeric-edited item with fixed {@code +}/{@code -} sign positions, {@code Z} suppression up to the
     * decimal point, {@code 9} digits and {@code ,}/{@code .} insertion (e.g. {@code -ZZZ,ZZZ,ZZZ.ZZ}).
     */
    @CobolSource(program = "CBTRN03C", paragraph = "1120-WRITE-DETAIL", note = "MOVE TO TRAN-REPORT-AMT")
    static String edit(BigDecimal value, String picture) {
        int scale = picture.contains(".") ? (int) picture.substring(picture.indexOf('.')).chars()
                .filter(c -> c == 'Z' || c == '9').count() : 0;
        int digits = (int) picture.chars().filter(c -> c == 'Z' || c == '9').count();
        BigDecimal moved = CobolDecimal.move(value, digits - scale, scale, true);
        String number = moved.unscaledValue().abs().toString();
        number = "0".repeat(Math.max(0, digits - number.length())) + number;
        boolean negative = moved.signum() < 0;
        boolean allZ = picture.chars().noneMatch(c -> c == '9');
        if (allZ && moved.signum() == 0) {
            return " ".repeat(picture.length());
        }
        StringBuilder out = new StringBuilder(picture.length());
        boolean suppressing = true;
        int d = 0;
        for (char p : picture.toCharArray()) {
            switch (p) {
                case '+' -> out.append(negative ? '-' : '+');
                case '-' -> out.append(negative ? '-' : ' ');
                case 'Z', '9' -> {
                    char digit = number.charAt(d++);
                    if (suppressing && digit == '0' && p == 'Z') {
                        out.append(' ');
                    } else {
                        suppressing = false;
                        out.append(digit);
                    }
                }
                case ',' -> out.append(suppressing ? ' ' : ',');
                case '.' -> {
                    suppressing = false;
                    out.append('.');
                }
                default -> out.append(p);
            }
        }
        return out.toString();
    }
}
