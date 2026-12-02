package com.carddemo.dataloader;

import com.carddemo.common.traceability.NoCobolSource;
import java.util.Objects;

/**
 * Reconciliation of one dataset: the source file against what PostgreSQL holds after the load.
 *
 * @param dataset  dataset name
 * @param file     source file, relative to the data directory
 * @param target   table or work dataset it was reconciled against
 * @param kind     how it was loaded
 * @param source   figures from the source file
 * @param loaded   figures read back from PostgreSQL
 * @param rejects  records rejected (a reject stops the load, so a report always shows 0)
 * @param note     extra explanation, or null
 */
@NoCobolSource(reason = "reconciliation report line")
public record DatasetReport(String dataset, String file, String target, Dataset.Kind kind, Summary source,
                            Summary loaded, int rejects, String note) {

    public boolean countsMatch() {
        return kind == Dataset.Kind.NOT_DATA ? loaded.count() == 0 : source.count() == loaded.count();
    }

    public boolean keysMatch() {
        return source.keys().equals(loaded.keys());
    }

    public boolean totalsMatch() {
        return source.totals().keySet().equals(loaded.totals().keySet())
                && source.totals().entrySet().stream()
                        .allMatch(e -> e.getValue().compareTo(loaded.totals().get(e.getKey())) == 0);
    }

    public boolean digestMatch() {
        return Objects.equals(source.digest(), loaded.digest());
    }

    public boolean ok() {
        return rejects == 0 && countsMatch() && keysMatch() && totalsMatch() && digestMatch();
    }
}
