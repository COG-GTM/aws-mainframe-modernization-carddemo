package com.carddemo.dataloader;

import com.carddemo.common.cobol.record.DecodedRecord;
import com.carddemo.common.cobol.record.RecordCodec;
import com.carddemo.common.traceability.NoCobolSource;
import java.nio.file.Path;
import java.sql.Connection;
import java.sql.DriverManager;
import java.sql.PreparedStatement;
import java.sql.SQLException;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.format.DateTimeFormatter;
import java.time.format.DateTimeParseException;
import java.time.format.ResolverStyle;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Function;

/**
 * IDCAMS {@code REPRO} into a table that already holds rows: the batch jobs that change the system of record
 * (COMBTRAN STEP10, CBIMPORT) write PostgreSQL with the s3.3 conversion rules, and the forms the s3.4 unloader needs
 * to write each record back byte for byte. Unlike the load, nothing is cleared: a record whose key is already stored
 * is a duplicate (VSAM status 22), kept out and reported.
 */
@NoCobolSource(reason = "IDCAMS REPRO into an owning service's table, shared by the batch jobs")
public final class TableAppender {

    private static final DateTimeFormatter FILE_TS =
            DateTimeFormatter.ofPattern("uuuu-MM-dd HH:mm:ss.SSSSSS").withResolverStyle(ResolverStyle.STRICT);
    private static final DateTimeFormatter DB2_TS =
            DateTimeFormatter.ofPattern("uuuu-MM-dd-HH.mm.ss.SSSSSS").withResolverStyle(ResolverStyle.STRICT);

    /** Rows written, and the keys of the records not written because the key was already stored. */
    @NoCobolSource(reason = "REPRO result")
    public record Result(int inserted, List<String> duplicateKeys) {
    }

    private final Dataset dataset;
    private final RecordCodec codec;

    /** {@code dataset} must be a table dataset; its copybook is read from {@code copybookDir} ({@code app/cpy}). */
    public TableAppender(Dataset dataset, Path copybookDir) {
        if (dataset.kind() != Dataset.Kind.TABLE) {
            throw new IllegalArgumentException(dataset.name() + " is not loaded into a table");
        }
        this.dataset = dataset;
        this.codec = DataLoader.codec(dataset, checkCopybookDir(copybookDir).resolveSibling("data"),
                SourceFormat.ASCII, new HashMap<>());
    }

    /** The table keys of {@code records} (ASCII copybook records), as the load would store them. */
    public List<String> keys(List<byte[]> records) {
        return records.stream().map(r -> DataLoader.keyOf(dataset.table(), codec.decode(r))).toList();
    }

    /** {@code copybookDir}, normalized; the loader reads {@code <data>/../cpy}, so the directory must be named cpy. */
    public static Path checkCopybookDir(Path copybookDir) {
        Path dir = copybookDir.toAbsolutePath().normalize();
        if (dir.getFileName() == null || !dir.getFileName().toString().equals("cpy")) {
            throw new IllegalArgumentException("copybook directory must be named cpy (the loader reads <data>/../cpy): "
                    + dir);
        }
        return dir;
    }

    /** The owning schema, e.g. {@code transaction}. */
    public String schema() {
        return dataset.table().schema();
    }

    /** Record length of the dataset's copybook record. */
    public int lrecl() {
        return codec.layout().length();
    }

    /**
     * Connects as the schema's owning role, {@code carddemo_<schema>} (or {@code <SCHEMA>_DB_USER}), with the
     * password from {@code <SCHEMA>_DB_PASSWORD} or {@code <secretsDir>/<schema>/spring.datasource.password}.
     */
    public static Connection connect(String jdbcUrl, String schema, Function<String, String> env, Path secretsDir)
            throws SQLException {
        return DriverManager.getConnection(jdbcUrl, DataLoaderCli.userFor(schema, env),
                DataLoaderCli.passwordFor(schema, env, secretsDir));
    }

    /**
     * Inserts {@code records} (ASCII, one copybook record each) in order on {@code connection}, which the caller
     * commits or rolls back. A record that fails a conversion rule throws {@link LoadException}.
     */
    public Result append(Connection connection, List<byte[]> records) throws SQLException {
        Dataset.Table table = dataset.table();
        TableImage image = new TableImage(dataset, codec);
        List<String> names = new ArrayList<>(table.columns().stream().map(Column::name).toList());
        names.addAll(table.constants().keySet());
        // rule S: each timestamp text column x_ts has a parsed x_at copy
        List<Integer> timestamps = new ArrayList<>();
        for (int c = 0; c < table.columns().size(); c++) {
            Column column = table.columns().get(c);
            if (column.rule() == Column.Rule.TIMESTAMP && column.name().endsWith("_ts")) {
                timestamps.add(c);
                names.add(column.name().substring(0, column.name().length() - 3) + "_at");
            }
        }
        String sql = "INSERT INTO " + table.qualified() + " (" + String.join(", ", names) + ") VALUES ("
                + String.join(", ", Collections.nCopies(names.size(), "?")) + ") ON CONFLICT DO NOTHING";
        String forms = DataLoader.formsTable(dataset);
        // a batch output (TRANSACT) is unloaded in its canonical encoding, so it never has source forms
        boolean output = Datasets.BATCH_OUTPUTS.contains(dataset);
        int inserted = 0;
        List<String> duplicates = new ArrayList<>();
        try (PreparedStatement insert = connection.prepareStatement(sql);
             PreparedStatement clearForms = connection.prepareStatement(
                     "DELETE FROM " + forms + " WHERE dataset = ? AND record_key = ?");
             PreparedStatement insertForm = connection.prepareStatement(
                     "INSERT INTO " + forms + " (dataset, record_key, item, form) VALUES (?, ?, ?, ?)")) {
            for (int i = 0; i < records.size(); i++) {
                byte[] record = records.get(i);
                String key;
                Object[] row;
                Map<String, String> observed;
                try {
                    DecodedRecord decoded = codec.decode(record);
                    key = DataLoader.keyOf(table, decoded);
                    row = row(table, decoded, key);
                    observed = image.observe(row, key, record);
                } catch (RuntimeException e) {
                    throw new LoadException(dataset.name() + " record " + (i + 1) + ": " + e.getMessage(), e);
                }
                for (int c = 0; c < row.length; c++) {
                    insert.setObject(c + 1, row[c]);
                }
                for (int t = 0; t < timestamps.size(); t++) {
                    insert.setObject(row.length + t + 1, parsedTimestamp((String) row[timestamps.get(t)]));
                }
                if (insert.executeUpdate() == 0) {
                    duplicates.add(key);
                    continue;
                }
                inserted++;
                if (!output) {
                    String recordKey = SourceForms.RECORD + key;
                    clearForms.setString(1, dataset.name());
                    clearForms.setString(2, recordKey);
                    clearForms.executeUpdate();
                    for (Map.Entry<String, String> form : observed.entrySet()) {
                        insertForm.setString(1, dataset.name());
                        insertForm.setString(2, recordKey);
                        insertForm.setString(3, form.getKey());
                        insertForm.setString(4, form.getValue());
                        insertForm.addBatch();
                    }
                }
                insertForm.executeBatch();
            }
        }
        return new Result(inserted, List.copyOf(duplicates));
    }

    /**
     * Rule S's parsed copy of a {@code PIC X(26)} timestamp: the file form {@code YYYY-MM-DD HH:MM:SS.ffffff}, the
     * DB2 form {@code YYYY-MM-DD-HH.MM.SS.ffffff}, or midnight of a date-only value; null otherwise.
     */
    static LocalDateTime parsedTimestamp(String text) {
        if (text == null) {
            return null;
        }
        String value = text.stripTrailing();
        try {
            if (value.length() == 26) {
                return LocalDateTime.parse(value, value.charAt(10) == ' ' ? FILE_TS : DB2_TS);
            }
            if (value.length() == 10) {
                return LocalDate.parse(value).atStartOfDay();
            }
        } catch (DateTimeParseException e) {
            return null;
        }
        return null;
    }

    private static Object[] row(Dataset.Table table, DecodedRecord decoded, String key) {
        List<Column> columns = table.columns();
        Object[] row = new Object[columns.size() + table.constants().size()];
        for (int c = 0; c < columns.size(); c++) {
            row[c] = DataLoader.value(columns.get(c), decoded, key);
        }
        int c = columns.size();
        for (Object constant : table.constants().values()) {
            row[c++] = constant;
        }
        return row;
    }
}
