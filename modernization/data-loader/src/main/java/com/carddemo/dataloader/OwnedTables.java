package com.carddemo.dataloader;

import com.carddemo.common.traceability.CobolSource;
import java.nio.file.Path;
import java.sql.Connection;
import java.sql.PreparedStatement;
import java.sql.SQLException;
import java.util.List;

/**
 * IDCAMS on a KSDS of record, run by the service that owns its table on its own connection (ADR-0004): REPRO into it
 * (the s3.3 conversion rules, existing keys kept) and TRANBKP's unload and keyed delete (architecture.md §11.1). The caller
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
                        Datasets.TRANSACTIONS, Datasets.DISCLOSURE_GROUPS).stream()
                .filter(t -> t.schema().equals(schema) && t.name().equals(name)).findFirst().orElse(null);
    }

    /**
     * {@code schema}'s batch output table (TRANSACT, ACCTDATA, TCATBALF) named {@code name}, or null: the KSDSs a
     * nightly cycle's later jobs read after earlier jobs rewrote them (INTCALC reads TCATBALF after POSTTRAN).
     */
    public static Dataset.Table unloadable(String schema, String name) {
        return Datasets.BATCH_OUTPUTS.stream().map(Dataset::table)
                .filter(t -> t.schema().equals(schema) && t.name().equals(name)).findFirst().orElse(null);
    }

    /** REPRO {@code records} (ASCII copybook records) into {@code table}; a key already stored is not loaded. */
    @CobolSource(program = "COMBTRAN", note = "STEP10 REPRO: duplicate keys are reported, not loaded")
    public static TableAppender.Result load(Connection connection, Dataset.Table table, List<byte[]> records,
                                            Path copybookDir) throws SQLException {
        return new TableAppender(dataset(table), copybookDir).append(connection, records);
    }

    /** TRANBKP STEP05R: REPRO FILEIN, the rows of a batch output table (TRANSACT) in key order. */
    @CobolSource(program = "TRANBKP", note = "STEP05R REPRO INFILE(FILEIN): the KSDS in key order")
    public static List<byte[]> unload(Connection connection, Dataset.Table table, Path copybookDir)
            throws SQLException {
        return DataUnloader.outputRecords(connection, output(table),
                TableAppender.checkCopybookDir(copybookDir).resolveSibling("data"));
    }

    /**
     * TRANBKP STEP05 (DELETE CLUSTER) after the backup is cataloged: deletes exactly the rows whose keys are in
     * {@code records}, the backup. A row stored after the unload survives, and a repeat deletes nothing more.
     */
    @CobolSource(program = "TRANBKP", note = "STEP05 DELETE CLUSTER: the rows in TRANSACT.BKUP(+1)")
    public static int delete(Connection connection, Dataset.Table table, List<byte[]> records, Path copybookDir)
            throws SQLException {
        Dataset dataset = output(table);
        if (table.keyColumns().size() != 1) {
            throw new IllegalArgumentException(table.qualified() + " does not have a single key column");
        }
        List<String> keys = new TableAppender(dataset, copybookDir).keys(records);
        int deleted = 0;
        try (PreparedStatement delete = connection.prepareStatement(
                "DELETE FROM " + table.qualified() + " WHERE " + table.keyColumns().get(0).name() + " = ?")) {
            for (String key : keys) {
                delete.setString(1, key);
                deleted += delete.executeUpdate();
            }
        }
        return deleted;
    }

    /**
     * DISCGRP STEP05 (DELETE CLUSTER) and STEP10 (DEFINE CLUSTER): the disclosure-group KSDS is emptied before STEP15
     * REPROs DISCGRP.PS into it. Returns the rows deleted.
     */
    @CobolSource(program = "DISCGRP", note = "STEP05 DELETE + STEP10 DEFINE AWS.M2.CARDDEMO.DISCGRP.VSAM.KSDS")
    public static int truncate(Connection connection, Dataset.Table table) throws SQLException {
        if (table != Datasets.DISCLOSURE_GROUPS) {
            throw new IllegalArgumentException(table.qualified() + " is not redefined by a batch job");
        }
        try (PreparedStatement delete = connection.prepareStatement("DELETE FROM " + table.qualified())) {
            return delete.executeUpdate();
        }
    }

    private static Dataset output(Dataset.Table table) {
        return Datasets.BATCH_OUTPUTS.stream().filter(d -> d.table() == table).findFirst()
                .orElseThrow(() -> new IllegalArgumentException(table.qualified() + " is not reset by a batch job"));
    }
}
