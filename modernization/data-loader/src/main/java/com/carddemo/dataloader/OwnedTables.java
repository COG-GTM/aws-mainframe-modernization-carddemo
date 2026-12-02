package com.carddemo.dataloader;

import com.carddemo.common.traceability.CobolSource;
import java.nio.file.Path;
import java.sql.Connection;
import java.sql.PreparedStatement;
import java.sql.SQLException;
import java.sql.Statement;
import java.util.List;

/**
 * IDCAMS on a KSDS of record, run by the service that owns its table on its own connection (ADR-0004): REPRO into it
 * (the s3.3 conversion rules, existing keys kept) and TRANBKP's unload-and-reset (architecture.md §11.1). The caller
 * commits or rolls back.
 */
@CobolSource(program = "COMBTRAN", note = "STEP10 REPRO into TRANSACT; also CBIMPORT's loads and TRANBKP's reset")
public final class OwnedTables {

    private OwnedTables() {
    }

    /** The table dataset that loads {@code table}: TRANSACT for transactions (never loaded from a sample file). */
    public static Dataset dataset(Dataset.Table table) {
        if (table == Datasets.TRANSACTIONS) {
            return Datasets.TRANSACT;
        }
        return Datasets.ALL.stream().filter(d -> d.kind() == Dataset.Kind.TABLE && d.table() == table).findFirst()
                .orElseThrow(() -> new IllegalArgumentException(table.qualified() + " has no table dataset"));
    }

    /** {@code schema}'s table named {@code name} that batch jobs load, or null. */
    public static Dataset.Table table(String schema, String name) {
        return List.of(Datasets.ACCOUNTS, Datasets.CUSTOMERS, Datasets.CARD_XREF, Datasets.CARDS,
                        Datasets.TRANSACTIONS).stream()
                .filter(t -> t.schema().equals(schema) && t.name().equals(name)).findFirst().orElse(null);
    }

    /** REPRO {@code records} (ASCII copybook records) into {@code table}; a key already stored is not loaded. */
    @CobolSource(program = "COMBTRAN", note = "STEP10 REPRO: duplicate keys are reported, not loaded")
    public static TableAppender.Result load(Connection connection, Dataset.Table table, List<byte[]> records,
                                            Path copybookDir) throws SQLException {
        return new TableAppender(dataset(table), copybookDir).append(connection, records);
    }

    /**
     * TRANBKP STEP05R and STEP05 in one transaction: {@code LOCK TABLE ... IN SHARE ROW EXCLUSIVE MODE}, so a
     * concurrent insert commits either before (and is backed up) or after (and stays), then the rows in key order,
     * then every row and the dataset's source forms deleted.
     */
    @CobolSource(program = "TRANBKP", note = "STEP05R REPRO to BKUP(+1), STEP05 DELETE CLUSTER")
    public static List<byte[]> unloadAndReset(Connection connection, Dataset.Table table, Path copybookDir)
            throws SQLException {
        Dataset dataset = dataset(table);
        if (!Datasets.BATCH_OUTPUTS.contains(dataset)) {
            throw new IllegalArgumentException(table.qualified() + " is not reset by a batch job");
        }
        try (Statement lock = connection.createStatement()) {
            lock.execute("LOCK TABLE " + table.qualified() + " IN SHARE ROW EXCLUSIVE MODE");
        }
        List<byte[]> records = DataUnloader.outputRecords(connection, dataset,
                TableAppender.checkCopybookDir(copybookDir).resolveSibling("data"));
        try (Statement delete = connection.createStatement();
             PreparedStatement forms = connection.prepareStatement(
                     "DELETE FROM " + DataLoader.formsTable(dataset) + " WHERE dataset = ?")) {
            delete.executeUpdate("DELETE FROM " + table.qualified());
            forms.setString(1, dataset.name());
            forms.executeUpdate();
        }
        return records;
    }
}
