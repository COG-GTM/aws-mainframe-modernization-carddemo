package com.carddemo.batch.creastmt;

import com.carddemo.batch.framework.BatchAbendException;
import com.carddemo.batch.framework.ReturnCode;
import com.carddemo.common.cobol.CobolDecimal;
import com.carddemo.common.cobol.ZonedDecimal;
import com.carddemo.common.traceability.CobolSource;
import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * CBSTM03A: one statement per CARDXREF record, as 80-byte text (STMTFILE) and 100-byte HTML (HTMLFILE) records.
 * File access goes through CBSTM03B in COBOL; here the caller hands over the TRNXFILE records in key order, the XREF
 * records in key order and the CUSTFILE/ACCTFILE records by key. Records are decoded single-byte strings.
 * <p>Deliberate deviations (prior-work-lessons): more than 51 cards or 10 transactions per card overflow
 * {@code WS-TRNX-TABLE} silently in COBOL and abend here with RC 16 (L25); customer names, addresses and transaction
 * descriptions are HTML-escaped ({@code & < >}), shortened by whole characters so the closing tag stays inside the
 * 100-byte record (L26). Data without those characters is byte-identical to CBSTM03A.
 */
@CobolSource(program = "CBSTM03A")
public final class CustomerStatements {

    static final int STMT_LRECL = 80;
    static final int HTML_LRECL = 100;
    static final int MAX_CARDS = 51;
    static final int MAX_TRANS = 10;

    private final List<String> stmt = new ArrayList<>();
    private final List<String> html = new ArrayList<>();

    /** One {@code WS-CARD-TBL} entry: the card number and its {@code WS-TRAN-TBL} records. */
    @CobolSource(program = "CBSTM03A", paragraph = "8500-READTRNX-READ", note = "WS-CARD-TBL OCCURS 51")
    record CardTransactions(String cardNum, List<String> transactions) {
    }

    public List<String> statements() {
        return stmt;
    }

    public List<String> htmlStatements() {
        return html;
    }

    /**
     * Mainline {@code 0000-START} .. {@code 1000-MAINLINE}: TRNXFILE is loaded into the table first, then each XREF
     * record gets its statement.
     */
    @CobolSource(program = "CBSTM03A", paragraph = "1000-MAINLINE")
    public CustomerStatements run(List<String> trnxFile, List<String> xrefFile, Map<String, String> customers,
                                  Map<String, String> accounts) {
        List<CardTransactions> table = loadTransactions(trnxFile);
        for (String xref : xrefFile) {
            String customer = lookup(customers, xref.substring(16, 25), "CUSTFILE", "2000-CUSTFILE-GET");
            String account = lookup(accounts, xref.substring(25, 36), "ACCTFILE", "3000-ACCTFILE-GET");
            createStatement(customer, account);
            writeTransactions(table, xref.substring(0, 16));
        }
        return this;
    }

    /** {@code 8100-TRNXFILE-OPEN} reads the first record, {@code 8500-READTRNX-READ} the rest into the table. */
    @CobolSource(program = "CBSTM03A", paragraph = "8500-READTRNX-READ")
    static List<CardTransactions> loadTransactions(List<String> trnxFile) {
        if (trnxFile.isEmpty()) {
            throw abend("8100-TRNXFILE-OPEN", "ERROR READING TRNXFILE RETURN CODE: 10");
        }
        List<CardTransactions> table = new ArrayList<>();
        String saveCard = null;
        for (String trnx : trnxFile) {
            String card = trnx.substring(0, 16);
            if (!card.equals(saveCard)) {
                if (table.size() == MAX_CARDS) {
                    throw overflow("more than " + MAX_CARDS + " cards in TRNXFILE");
                }
                table.add(new CardTransactions(card, new ArrayList<>()));
                saveCard = card;
            }
            List<String> transactions = table.get(table.size() - 1).transactions();
            if (transactions.size() == MAX_TRANS) {
                throw overflow("more than " + MAX_TRANS + " transactions for card " + card);
            }
            transactions.add(trnx);
        }
        return table;
    }

    private static String lookup(Map<String, String> records, String key, String dd, String paragraph) {
        String record = records.get(key);
        if (record == null) {
            throw abend(paragraph, "ERROR READING " + dd + " RETURN CODE: 23");
        }
        return record;
    }

    @CobolSource(program = "CBSTM03A", paragraph = "5000-CREATE-STATEMENT")
    void createStatement(String customer, String account) {
        stmt.add(repeat('*', 31) + "START OF STATEMENT" + repeat('*', 31));
        writeHtmlHeader(account.substring(0, 11));
        String name = fit(delimitedBySpace(customer.substring(9, 34)) + " " + delimitedBySpace(customer.substring(34, 59))
                + " " + delimitedBySpace(customer.substring(59, 84)) + " ", 75);
        String add1 = customer.substring(84, 134);
        String add2 = customer.substring(134, 184);
        String add3 = fit(delimitedBySpace(customer.substring(184, 234)) + " "
                + delimitedBySpace(customer.substring(234, 236)) + " " + delimitedBySpace(customer.substring(236, 239))
                + " " + delimitedBySpace(customer.substring(239, 249)) + " ", 80);
        String acctId = fit(account.substring(0, 11), 20);
        BigDecimal balance = ZonedDecimal.decode(account.substring(12, 24), 2, true);
        String currBal = edit(CobolDecimal.move(balance, 9, 2, true), false);
        String fico = fit(customer.substring(329, 332), 20);
        writeHtmlNameAddressBasics(name, add1, add2, add3, acctId, currBal, fico);
        String dashes = repeat('-', 80);
        stmt.add(name + "     ");
        stmt.add(add1 + spaces(30));
        stmt.add(add2 + spaces(30));
        stmt.add(add3);
        stmt.add(dashes);
        stmt.add(spaces(33) + "Basic Details " + spaces(33));
        stmt.add(dashes);
        stmt.add("Account ID         :" + acctId + spaces(40));
        stmt.add("Current Balance    :" + currBal + spaces(47));
        stmt.add("FICO Score         :" + fico + spaces(40));
        stmt.add(dashes);
        stmt.add(spaces(30) + "TRANSACTION SUMMARY " + spaces(30));
        stmt.add(dashes);
        stmt.add(fit("Tran ID", 16) + fit("Tran Details", 51) + "  Tran Amount");
        stmt.add(dashes);
    }

    /** {@code 4000-TRNXFILE-GET}: the table is scanned until a card number above the XREF card. */
    @CobolSource(program = "CBSTM03A", paragraph = "4000-TRNXFILE-GET")
    void writeTransactions(List<CardTransactions> table, String xrefCard) {
        BigDecimal total = BigDecimal.ZERO.setScale(2);
        for (CardTransactions card : table) {
            if (card.cardNum().compareTo(xrefCard) > 0) {
                break;
            }
            if (card.cardNum().equals(xrefCard)) {
                for (String trnx : card.transactions()) {
                    BigDecimal amount = writeTransaction(trnx);
                    total = CobolDecimal.move(total.add(amount), 9, 2, true);
                }
            }
        }
        stmt.add(repeat('-', 80));
        stmt.add("Total EXP:" + spaces(56) + "$" + edit(total, true));
        stmt.add(repeat('*', 32) + "END OF STATEMENT" + repeat('*', 32));
        fixed("<tr>", L10, "<h3>End of Statement</h3>", "</td>", "</tr>", "</table>", "</body>", "</html>");
    }

    @CobolSource(program = "CBSTM03A", paragraph = "6000-WRITE-TRANS")
    BigDecimal writeTransaction(String trnx) {
        String tranId = trnx.substring(16, 32);
        String tranDt = trnx.substring(48, 97);
        BigDecimal amount = ZonedDecimal.decode(trnx.substring(148, 159), 2, true);
        String tranAmt = edit(amount, true);
        stmt.add(tranId + " " + tranDt + "$" + tranAmt);
        fixed("<tr>", L58);
        paragraph("<p>", tranId, false);
        fixed("</td>", L61);
        paragraph("<p>", tranDt, false);
        fixed("</td>", L64);
        paragraph("<p>", tranAmt, false);
        fixed("</td>", "</tr>");
        return amount;
    }

    private static final String L10 = "<td colspan=\"3\" style=\"padding:0px 5px;background-color:#1d1d96b3;\">";
    private static final String L15 = "<td colspan=\"3\" style=\"padding:0px 5px;background-color:#FFAF33;\">";
    private static final String L22_35 = "<td colspan=\"3\" style=\"padding:0px 5px;background-color:#f2f2f2;\">";
    private static final String L30_42 =
            "<td colspan=\"3\" style=\"padding:0px 5px;background-color:#33FFD1; text-align:center;\">";
    private static final String L47 =
            "<td style=\"width:25%; padding:0px 5px; background-color:#33FF5E; text-align:left;\">";
    private static final String L50 =
            "<td style=\"width:55%; padding:0px 5px; background-color:#33FF5E; text-align:left;\">";
    private static final String L53 =
            "<td style=\"width:20%; padding:0px 5px; background-color:#33FF5E; text-align:right;\">";
    private static final String L58 =
            "<td style=\"width:25%; padding:0px 5px; background-color:#f2f2f2; text-align:left;\">";
    private static final String L61 =
            "<td style=\"width:55%; padding:0px 5px; background-color:#f2f2f2; text-align:left;\">";
    private static final String L64 =
            "<td style=\"width:20%; padding:0px 5px; background-color:#f2f2f2; text-align:right;\">";
    private static final String P16 = "<p style=\"font-size:16px\">";

    @CobolSource(program = "CBSTM03A", paragraph = "5100-WRITE-HTML-HEADER")
    void writeHtmlHeader(String acctId) {
        fixed("<!DOCTYPE html>", "<html lang=\"en\">", "<head>", "<meta charset=\"utf-8\">",
                "<title>HTML Table Layout</title>", "</head>", "<body style=\"margin:0px;\">",
                "<table  align=\"center\" frame=\"box\" style=\"width:70%; font:12px Segoe UI,sans-serif;\">",
                "<tr>", L10);
        fixed("<h3>Statement for Account Number: " + fit(acctId, 20) + "</h3>");
        fixed("</td>", "</tr>", "<tr>", L15, P16 + "Bank of XYZ</p>", "<p>410 Terry Ave N</p>",
                "<p>Seattle WA 99999</p>", "</td>", "</tr>", "<tr>", L22_35);
    }

    @CobolSource(program = "CBSTM03A", paragraph = "5200-WRITE-HTML-NMADBS")
    void writeHtmlNameAddressBasics(String name, String add1, String add2, String add3, String acctId,
                                    String currBal, String fico) {
        paragraph(P16, name.substring(0, 50), true);
        paragraph("<p>", add1, true);
        paragraph("<p>", add2, true);
        paragraph("<p>", add3, true);
        fixed("</td>", "</tr>", "<tr>", L30_42, P16 + "Basic Details</p>", "</td>", "</tr>", "<tr>", L22_35);
        fixed("<p>Account ID         : " + acctId + "</p>", "<p>Current Balance    : " + currBal + "</p>",
                "<p>FICO Score         : " + fico + "</p>");
        fixed("</td>", "</tr>", "<tr>", L30_42, P16 + "Transaction Summary</p>", "</td>", "</tr>", "<tr>", L47,
                P16 + "Tran ID</p>", "</td>", L50, P16 + "Tran Details</p>", "</td>", L53, P16 + "Amount</p>",
                "</td>", "</tr>");
    }

    /**
     * {@code STRING open field DELIMITED BY '  ' '  ' '</p>'} (name and address lines, {@code trimAtDoubleSpace}) or
     * {@code STRING open field DELIMITED BY '*' '</p>'} (whole field), with the L26 escaping of the field.
     */
    private void paragraph(String open, String field, boolean trimAtDoubleSpace) {
        String value = field;
        String close = "</p>";
        if (trimAtDoubleSpace) {
            int cut = value.indexOf("  ");
            value = cut < 0 ? value : value.substring(0, cut);
            close = "  </p>";
        }
        StringBuilder escaped = new StringBuilder();
        int room = HTML_LRECL - open.length() - close.length();
        for (char c : value.toCharArray()) {
            String piece = switch (c) {
                case '&' -> "&amp;";
                case '<' -> "&lt;";
                case '>' -> "&gt;";
                default -> String.valueOf(c);
            };
            if (escaped.length() + piece.length() > room) {
                break;
            }
            escaped.append(piece);
        }
        html.add(fit(open + escaped + close, HTML_LRECL));
    }

    private void fixed(String... lines) {
        for (String line : lines) {
            html.add(fit(line, HTML_LRECL));
        }
    }

    /** {@code STRING field DELIMITED BY ' '}: the characters before the first space. */
    static String delimitedBySpace(String field) {
        int space = field.indexOf(' ');
        return space < 0 ? field : field.substring(0, space);
    }

    /**
     * {@code PIC 9(9).99-} ({@code ST-CURR-BAL}, {@code suppress=false}) or {@code PIC Z(9).99-}
     * ({@code ST-TRANAMT}, {@code ST-TOTAL-TRAMT}).
     */
    @CobolSource(program = "CBSTM03A", paragraph = "6000-WRITE-TRANS", note = "MOVE TRNX-AMT TO ST-TRANAMT")
    static String edit(BigDecimal value, boolean suppress) {
        BigDecimal moved = CobolDecimal.move(value, 9, 2, true);
        String digits = String.format("%011d", moved.unscaledValue().abs());
        String integer = digits.substring(0, 9);
        if (suppress) {
            String stripped = integer.replaceFirst("^0+", "");
            integer = spaces(9 - stripped.length()) + stripped;
        }
        return integer + "." + digits.substring(9) + (moved.signum() < 0 ? "-" : " ");
    }

    private static BatchAbendException abend(String paragraph, String message) {
        return BatchAbendException.cee3abd(0, "CBSTM03A", paragraph, message);
    }

    private static BatchAbendException overflow(String message) {
        return new BatchAbendException(ReturnCode.ABEND, "CBSTM03A", "8500-READTRNX-READ",
                "WS-TRNX-TABLE overflow (L25, deliberate abend): " + message, null);
    }

    static String fit(String text, int width) {
        return text.length() >= width ? text.substring(0, width) : text + spaces(width - text.length());
    }

    private static String spaces(int n) {
        return " ".repeat(n);
    }

    private static String repeat(char c, int n) {
        return String.valueOf(c).repeat(n);
    }
}
