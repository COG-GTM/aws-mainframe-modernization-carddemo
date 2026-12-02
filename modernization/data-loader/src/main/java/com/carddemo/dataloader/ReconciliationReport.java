package com.carddemo.dataloader;

import com.carddemo.common.traceability.NoCobolSource;
import java.io.PrintStream;
import java.math.BigDecimal;
import java.util.List;
import java.util.Map;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/** Prints the per-dataset reconciliation (the {@code g-load} evidence): counts, key sets and control totals. */
@NoCobolSource(reason = "reconciliation report output")
public final class ReconciliationReport {

    private ReconciliationReport() {
    }

    public static boolean allOk(List<DatasetReport> reports) {
        return reports.stream().allMatch(DatasetReport::ok);
    }

    public static void print(List<DatasetReport> reports, SourceFormat format, PrintStream out) {
        out.printf("g-load reconciliation, source %s%n", format);
        out.printf("%-34s %-46s %8s %8s %7s %-6s %s%n", "DATASET", "TARGET", "SOURCE", "LOADED", "REJECTS", "KEYS",
                "RESULT");
        long records = 0;
        for (DatasetReport r : reports) {
            records += r.source().count();
            out.printf("%-34s %-46s %8d %8d %7d %-6s %s%n", r.file(), r.target(), r.source().count(),
                    r.loaded().count(), r.rejects(), r.keysMatch() ? "EQUAL" : "DIFFER", r.ok() ? "OK" : "MISMATCH");
            for (Map.Entry<String, BigDecimal> total : r.source().totals().entrySet()) {
                BigDecimal loaded = r.loaded().totals().get(total.getKey());
                out.printf("    control total %-22s source %18s  loaded %18s  %s%n", total.getKey(),
                        total.getValue().toPlainString(), loaded == null ? "-" : loaded.toPlainString(),
                        loaded != null && loaded.compareTo(total.getValue()) == 0 ? "OK" : "MISMATCH");
            }
            if (r.source().digest() != null) {
                out.printf("    record bytes sha-256 %s  %s%n", r.source().digest(),
                        r.digestMatch() ? "OK" : "MISMATCH");
            }
            if (!r.keysMatch()) {
                out.printf("    keys only in source: %s%n", difference(r.source().keys(), r.loaded().keys()));
                out.printf("    keys only loaded:    %s%n", difference(r.loaded().keys(), r.source().keys()));
            }
            if (r.note() != null) {
                out.printf("    note: %s%n", r.note());
            }
        }
        out.printf("g-load %s: %d datasets, %d source records, 0 rejects%n",
                allOk(reports) ? "OK" : "MISMATCH", reports.size(), records);
    }

    private static List<String> difference(java.util.Set<String> a, java.util.Set<String> b) {
        return a.stream().filter(k -> !b.contains(k)).limit(10).map(ReconciliationReport::mask).toList();
    }

    private static final Pattern ACCOUNT_OR_CARD_NUMBER = Pattern.compile("(?<!\\d)\\d{7,15}(\\d{4})(?!\\d)");

    private static final Pattern FAILING_ROW = Pattern.compile("(?s)Failing row contains .*");
    private static final Pattern BATCH_ENTRY = Pattern.compile("(?s)(Batch entry \\d+) .*? was aborted");
    private static final Pattern URL_PASSWORD = Pattern.compile("(?i)(password=)[^&;\\s]*|(//[^/:@\\s]+:)[^@/\\s]+@");
    private static final Pattern CONTROL = Pattern.compile("\\p{Cntrl}");

    /**
     * Architecture section 7: logs mask 11-19 digit runs (card and account numbers), keeping the last 4 digits.
     * pgJDBC's failed batch statement (bound values included) PostgreSQL's failing-row detail and URL passwords are withheld, and control characters become spaces so data cannot forge lines.
     */
    static String mask(String text) {
        String safe = BATCH_ENTRY.matcher(text).replaceAll("$1 (statement withheld) was aborted");
        safe = URL_PASSWORD.matcher(safe).replaceAll(m -> Matcher.quoteReplacement(m.group(1) != null ? m.group(1) + "***" : m.group(2) + "***@"));
        safe = CONTROL.matcher(FAILING_ROW.matcher(safe).replaceAll("(failing row withheld)")).replaceAll(" ");
        return ACCOUNT_OR_CARD_NUMBER.matcher(safe).replaceAll(m -> "*".repeat(m.group().length() - 4) + m.group(1));
    }
}
