package com.aws.carddemo.service;

import com.aws.carddemo.domain.Account;
import com.aws.carddemo.domain.CardXref;
import com.aws.carddemo.domain.Customer;
import com.aws.carddemo.domain.Transaction;
import com.aws.carddemo.repository.AccountRepository;
import com.aws.carddemo.repository.CardXrefRepository;
import com.aws.carddemo.repository.CustomerRepository;
import com.aws.carddemo.repository.TransactionRepository;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.math.BigDecimal;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import org.springframework.data.domain.Sort;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

/**
 * CBSTM03A/CBSTM03B - account statements in plain text (STMTFILE, LRECL 80) and HTML (HTMLFILE).
 * CBSTM03B was the file-I/O subroutine; its role is taken by the repositories.
 */
@Service
public class StatementService {

    private static final String DASHES = "-".repeat(80);

    private final CardXrefRepository xrefs;
    private final CustomerRepository customers;
    private final AccountRepository accounts;
    private final TransactionRepository transactions;

    public StatementService(CardXrefRepository xrefs, CustomerRepository customers, AccountRepository accounts,
                            TransactionRepository transactions) {
        this.xrefs = xrefs;
        this.customers = customers;
        this.accounts = accounts;
        this.transactions = transactions;
    }

    public record Result(int statements, Path textFile, Path htmlFile) {
    }

    @Transactional(readOnly = true)
    public Result generate(Path outputDir) {
        StringBuilder text = new StringBuilder();
        StringBuilder html = new StringBuilder();
        int count = 0;
        for (CardXref xref : xrefs.findAll(Sort.by("cardNumber"))) {
            Customer cust = customers.findById(xref.getCustomerId()).orElse(null);
            Account acct = accounts.findById(xref.getAccountId()).orElse(null);
            if (cust == null || acct == null) {
                continue;
            }
            List<Transaction> trans = transactions.findByCardNumberOrderByTransactionId(xref.getCardNumber());
            writeText(text, cust, acct, trans);
            writeHtml(html, cust, acct, trans);
            count++;
        }
        try {
            Files.createDirectories(outputDir);
            Path txt = com.aws.carddemo.util.PrivateFiles.writeString(outputDir.resolve("STATEMNT.PS.txt"), text.toString());
            Path htm = com.aws.carddemo.util.PrivateFiles.writeString(outputDir.resolve("STATEMNT.HTML"), html.toString());
            return new Result(count, txt, htm);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    static String fullName(Customer c) {
        return String.join(" ", nz(c.getFirstName()), nz(c.getMiddleName()), nz(c.getLastName()))
                .replaceAll(" +", " ").trim();
    }

    static String addressLine3(Customer c) {
        return String.join(" ", nz(c.getAddressLine3()), nz(c.getStateCode()), nz(c.getCountryCode()),
                nz(c.getZip())).replaceAll(" +", " ").trim();
    }

    /** 5000-CREATE-STATEMENT / 6000-WRITE-TRANS / 4000-TRNXFILE-GET (ST-LINE0 .. ST-LINE15). */
    void writeText(StringBuilder out, Customer cust, Account acct, List<Transaction> trans) {
        line(out, ReportFormat.center("START OF STATEMENT", 80, '*'));
        line(out, ReportFormat.pad(fullName(cust), 80));
        line(out, ReportFormat.pad(cust.getAddressLine1(), 80));
        line(out, ReportFormat.pad(cust.getAddressLine2(), 80));
        line(out, ReportFormat.pad(addressLine3(cust), 80));
        line(out, DASHES);
        line(out, ReportFormat.center("Basic Details", 80, ' '));
        line(out, DASHES);
        line(out, ReportFormat.pad(ReportFormat.pad("Account ID         :", 20) + acct.getAccountId(), 80));
        line(out, ReportFormat.pad(ReportFormat.pad("Current Balance    :", 20)
                + ReportFormat.amount(acct.getCurrentBalance()), 80));
        line(out, ReportFormat.pad(ReportFormat.pad("FICO Score         :", 20) + cust.getFicoCreditScore(), 80));
        line(out, DASHES);
        line(out, ReportFormat.center("TRANSACTION SUMMARY", 80, ' '));
        line(out, DASHES);
        line(out, ReportFormat.pad("Tran ID", 16) + ReportFormat.pad("Tran Details", 51)
                + ReportFormat.pad(" Tran Amount", 13));
        line(out, DASHES);
        BigDecimal total = BigDecimal.ZERO.setScale(2);
        for (Transaction t : trans) {
            total = total.add(t.getAmount());
            line(out, ReportFormat.pad(t.getTransactionId(), 16) + " " + ReportFormat.pad(t.getDescription(), 49)
                    + "$" + ReportFormat.amount(t.getAmount()));
        }
        line(out, DASHES);
        line(out, ReportFormat.pad("Total EXP:", 10) + " ".repeat(56) + "$" + ReportFormat.amount(total));
        line(out, ReportFormat.center("END OF STATEMENT", 80, '*'));
    }

    void writeHtml(StringBuilder out, Customer cust, Account acct, List<Transaction> trans) {
        out.append("<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n")
                .append("<title>Statement for account ").append(acct.getAccountId()).append("</title>\n</head>\n")
                .append("<body style=\"margin:0px;\">\n")
                .append("<table align=\"center\" frame=\"box\" style=\"width:70%; font:12px Segoe UI,sans-serif;\">\n")
                .append("<tr><td colspan=\"3\" style=\"padding:0px 5px; background-color:#1d1d96b3;\">")
                .append("<h3>Statement for Account Number: ").append(acct.getAccountId()).append("</h3></td></tr>\n")
                .append("<tr><td colspan=\"3\" style=\"padding:0px 5px; background-color:#FFAF33;\">")
                .append("<p style=\"font-size:16px\">Bank of XYZ</p><p>410 Terry Ave N</p><p>Seattle WA 99999</p>")
                .append("</td></tr>\n")
                .append("<tr><td colspan=\"3\" style=\"padding:0px 5px; background-color:#f2f2f2;\">")
                .append("<p style=\"font-size:16px\">").append(ReportFormat.html(fullName(cust))).append("</p>")
                .append("<p>").append(ReportFormat.html(cust.getAddressLine1())).append("</p>")
                .append("<p>").append(ReportFormat.html(cust.getAddressLine2())).append("</p>")
                .append("<p>").append(ReportFormat.html(addressLine3(cust))).append("</p></td></tr>\n")
                .append("<tr><td colspan=\"3\" style=\"padding:0px 5px; background-color:#33FFD1; text-align:center;\">")
                .append("<p style=\"font-size:16px\">Basic Details</p></td></tr>\n")
                .append("<tr><td colspan=\"3\" style=\"padding:0px 5px; background-color:#f2f2f2;\">")
                .append("<p>Account ID         : ").append(acct.getAccountId()).append("</p>")
                .append("<p>Current Balance    : ").append(ReportFormat.amount(acct.getCurrentBalance()).trim())
                .append("</p><p>FICO Score         : ").append(cust.getFicoCreditScore()).append("</p></td></tr>\n")
                .append("<tr><td colspan=\"3\" style=\"padding:0px 5px; background-color:#33FFD1; text-align:center;\">")
                .append("<p style=\"font-size:16px\">Transaction Summary</p></td></tr>\n")
                .append("<tr><td style=\"width:25%;\"><p style=\"font-size:16px\">Tran ID</p></td>")
                .append("<td style=\"width:55%;\"><p style=\"font-size:16px\">Tran Details</p></td>")
                .append("<td style=\"width:20%; text-align:right;\"><p style=\"font-size:16px\">Amount</p></td></tr>\n");
        BigDecimal total = BigDecimal.ZERO.setScale(2);
        for (Transaction t : trans) {
            total = total.add(t.getAmount());
            out.append("<tr><td>").append(ReportFormat.html(t.getTransactionId())).append("</td><td>")
                    .append(ReportFormat.html(t.getDescription())).append("</td><td style=\"text-align:right;\">$")
                    .append(ReportFormat.amount(t.getAmount()).trim()).append("</td></tr>\n");
        }
        out.append("<tr><td colspan=\"2\"><b>Total EXP:</b></td><td style=\"text-align:right;\"><b>$")
                .append(ReportFormat.amount(total).trim()).append("</b></td></tr>\n")
                .append("<tr><td colspan=\"3\" style=\"text-align:center;\"><h3>End of Statement</h3></td></tr>\n")
                .append("</table>\n</body>\n</html>\n");
    }

    private static void line(StringBuilder out, String s) {
        out.append(s).append('\n');
    }

    private static String nz(String s) {
        return s == null ? "" : s.trim();
    }
}
