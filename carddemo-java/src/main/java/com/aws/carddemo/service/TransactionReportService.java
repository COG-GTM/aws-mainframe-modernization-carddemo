package com.aws.carddemo.service;

import com.aws.carddemo.domain.CardXref;
import com.aws.carddemo.domain.Transaction;
import com.aws.carddemo.domain.TransactionCategoryId;
import com.aws.carddemo.repository.CardXrefRepository;
import com.aws.carddemo.repository.TransactionCategoryRepository;
import com.aws.carddemo.repository.TransactionRepository;
import com.aws.carddemo.repository.TransactionTypeRepository;
import com.aws.carddemo.util.CobolDates;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.math.BigDecimal;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Objects;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

/** CBTRN03C (TRANREPT JCL) - transaction detail report for a processing-date range (LRECL 133). */
@Service
public class TransactionReportService {

    /** WS-PAGE-SIZE. */
    static final int PAGE_SIZE = 20;

    private final TransactionRepository transactions;
    private final CardXrefRepository xrefs;
    private final TransactionTypeRepository types;
    private final TransactionCategoryRepository categories;

    public TransactionReportService(TransactionRepository transactions, CardXrefRepository xrefs,
                                    TransactionTypeRepository types, TransactionCategoryRepository categories) {
        this.transactions = transactions;
        this.xrefs = xrefs;
        this.types = types;
        this.categories = categories;
    }

    public record Result(int transactions, BigDecimal grandTotal, Path reportFile, String report) {
    }

    @Transactional(readOnly = true)
    public Result generate(String startDate, String endDate, Path outputDir) {
        return generate(startDate, endDate, outputDir, "TRANREPT.txt");
    }

    @Transactional(readOnly = true)
    public Result generate(String startDate, String endDate, Path outputDir, String fileName) {
        if (!CobolDates.isValidDate(startDate) || !CobolDates.isValidDate(endDate)) {
            throw new IllegalArgumentException("startDate/endDate must be YYYY-MM-DD");
        }
        List<Transaction> list = transactions.findProcessedBetween(startDate, endDate);
        StringBuilder out = new StringBuilder();
        BigDecimal pageTotal = BigDecimal.ZERO.setScale(2);
        BigDecimal accountTotal = BigDecimal.ZERO.setScale(2);
        BigDecimal grandTotal = BigDecimal.ZERO.setScale(2);
        long lineCounter = 0;
        String currentCard = null;
        boolean first = true;

        for (Transaction t : list) {
            if (first) {
                lineCounter += header(out, startDate, endDate);
                first = false;
            }
            if (!Objects.equals(currentCard, t.getCardNumber())) {
                if (currentCard != null) {
                    lineCounter += accountTotals(out, accountTotal);
                    accountTotal = BigDecimal.ZERO.setScale(2);
                }
                currentCard = t.getCardNumber();
            }
            // 1110-WRITE-PAGE-TOTALS / 1120-WRITE-HEADERS every WS-PAGE-SIZE lines
            if (lineCounter > 0 && lineCounter % PAGE_SIZE == 0) {
                lineCounter += pageTotals(out, pageTotal);
                pageTotal = BigDecimal.ZERO.setScale(2);
                lineCounter += header(out, startDate, endDate);
            }
            pageTotal = pageTotal.add(t.getAmount());
            accountTotal = accountTotal.add(t.getAmount());
            grandTotal = grandTotal.add(t.getAmount());
            out.append(detail(t)).append('\n');
            lineCounter++;
        }
        if (!first) {
            accountTotals(out, accountTotal);
            pageTotals(out, pageTotal);
            out.append(ReportFormat.pad("Grand Total", 86)).append(ReportFormat.signedAmount(grandTotal)).append('\n');
        }
        try {
            Files.createDirectories(outputDir);
            Path file = com.aws.carddemo.util.PrivateFiles.writeString(outputDir.resolve(fileName), out.toString());
            return new Result(list.size(), grandTotal, file, out.toString());
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    private int header(StringBuilder out, String start, String end) {
        out.append(ReportFormat.pad("DALYREPT", 38)).append(ReportFormat.pad("Daily Transaction Report", 41))
                .append("Date Range: ").append(start).append(" to ").append(end).append('\n');
        out.append('\n');
        out.append(ReportFormat.pad("Transaction ID", 17)).append(ReportFormat.pad("Account ID", 12))
                .append(ReportFormat.pad("Transaction Type", 19)).append(ReportFormat.pad("Tran Category", 35))
                .append(ReportFormat.pad("Tran Source", 14)).append(String.format("%16s", "Amount")).append('\n');
        out.append("-".repeat(133)).append('\n');
        return 4;
    }

    /** 1120-WRITE-DETAIL with 1500-A/B/C lookups of XREF, TRANTYPE and TRANCATG. */
    private String detail(Transaction t) {
        String acct = xrefs.findById(t.getCardNumber()).map(CardXref::getAccountId)
                .map(a -> String.format("%011d", a)).orElse("");
        String typeDesc = types.findById(t.getTypeCode()).map(x -> x.getDescription()).orElse("");
        String catDesc = categories.findById(new TransactionCategoryId(t.getTypeCode(), t.getCategoryCode()))
                .map(x -> x.getDescription()).orElse("");
        return ReportFormat.pad(t.getTransactionId(), 17)
                + ReportFormat.pad(acct, 12)
                + ReportFormat.pad(t.getTypeCode() + "-" + typeDesc, 19)
                + ReportFormat.pad(String.format("%04d", t.getCategoryCode()) + "-" + catDesc, 35)
                + ReportFormat.pad(t.getSource(), 14)
                + ReportFormat.signedAmount(t.getAmount());
    }

    private int accountTotals(StringBuilder out, BigDecimal total) {
        out.append(ReportFormat.pad("Account Total", 86)).append(ReportFormat.signedAmount(total)).append('\n');
        out.append("-".repeat(133)).append('\n');
        return 2;
    }

    private int pageTotals(StringBuilder out, BigDecimal total) {
        out.append(ReportFormat.pad("Page Total", 86)).append(ReportFormat.signedAmount(total)).append('\n');
        out.append("-".repeat(133)).append('\n');
        return 2;
    }
}
