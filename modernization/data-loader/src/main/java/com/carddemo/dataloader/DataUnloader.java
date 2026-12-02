package com.carddemo.dataloader;

import com.carddemo.common.cobol.record.FixedLengthFile;
import com.carddemo.common.cobol.record.LineSequentialFile;
import com.carddemo.common.cobol.record.RecordCodec;
import com.carddemo.common.cobol.record.RecordLayout;
import com.carddemo.common.traceability.CobolSource;
import com.carddemo.common.traceability.NoCobolSource;
import com.carddemo.dataloader.Dataset.Kind;
import com.carddemo.dataloader.Dataset.Table;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.sql.Connection;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.time.LocalDate;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
import java.util.stream.Collectors;

/**
 * s3.4 table-to-file unloader, the reverse of {@link DataLoader}: each loaded dataset is written back in its copybook's
 * fixed-width layout (EBCDIC RECFM=F, or ASCII line sequential), table rows in VSAM key order, raw datasets in record
 * order. Columns go through RecordCodec, then the {@code load_source_form} rows restore what the schema cannot hold,
 * so load then unload reproduces the source files byte for byte except the {@link ReviewedException}s. Each schema is
 * read as its own role through the loader's {@link DataLoader.Connections}.
 */
@CobolSource(program = "TRANBKP", note = "STEP05R REPROC: IDCAMS REPRO FILEIN (VSAM KSDS) to FILEOUT (sequential)")
@CobolSource(program = "CBEXPORT", note = "EXPORT.DATA is written back from the stored CBEXPORT records")
public final class DataUnloader {

    /**
     * @param dataDir     app/data directory (copybooks are read from its sibling {@code cpy})
     * @param format      layout and code page to write
     * @param sampleUsers also unload USRSEC from auth.users
     * @param outDir      files go to {@code <outDir>/<EBCDIC|ASCII>/<source file name>}
     */
    @NoCobolSource(reason = "unloader options")
    public record Options(Path dataDir, SourceFormat format, boolean sampleUsers, Path outDir) {
    }

    /** One file written. */
    @NoCobolSource(reason = "unloaded file")
    public record Unloaded(Dataset dataset, String file, Path path, int records, byte[] bytes) {
    }

    private final Options options;
    private final DataLoader.Connections connections;
    private final Map<String, RecordLayout> layouts = new TreeMap<>();

    public DataUnloader(Options options, DataLoader.Connections connections) {
        this.options = options;
        this.connections = connections;
    }

    /** Writes every selected dataset; throws {@link LoadException} if a read or write fails. */
    @CobolSource(program = "TRANBKP")
    public List<Unloaded> run() {
        Map<String, Connection> open = new LinkedHashMap<>();
        try {
            List<Unloaded> unloaded = new ArrayList<>();
            for (Dataset dataset : selected()) {
                String schema = dataset.table() == null ? "batch" : dataset.table().schema();
                Connection connection = open.get(schema);
                if (connection == null) {
                    connection = connections.open(schema);
                    connection.setReadOnly(true);
                    open.put(schema, connection);
                }
                unloaded.add(unload(dataset, connection));
            }
            return unloaded;
        } catch (SQLException e) {
            throw new LoadException("unload read failed: " + DataLoader.sqlError(e), e);
        } finally {
            for (Connection connection : open.values()) {
                try {
                    connection.close();
                } catch (SQLException ignored) {
                    // read-only: nothing to lose
                }
            }
        }
    }

    /** The datasets {@link DataLoader} loads for the same options. */
    List<Dataset> selected() {
        return Datasets.ALL.stream()
                .filter(d -> d.file(options.format()) != null)
                .filter(d -> d.table() != Datasets.USERS || options.sampleUsers())
                .toList();
    }

    private Unloaded unload(Dataset dataset, Connection connection) throws SQLException {
        RecordCodec codec = DataLoader.codec(dataset, options.dataDir(), options.format(), layouts);
        SourceForms forms = forms(connection, formsDataset(dataset));
        List<String> keys = new ArrayList<>();
        List<byte[]> records = switch (dataset.kind()) {
            case TABLE, ALIAS -> tableRecords(connection, dataset, codec, forms, keys);
            case WORK -> rawRecords(connection, "SELECT record_seq, record FROM " + DataLoader.WORK_TABLE
                    + " WHERE dataset = ? ORDER BY record_seq", dataset.work().dataset(), keys);
            case STAGING -> stagingRecords(connection, keys);
            case NOT_DATA -> placeholderRecords(connection, dataset, codec, forms, keys);
        };
        byte[] bytes;
        if (options.format() == SourceFormat.EBCDIC) {
            bytes = FixedLengthFile.join(records);
        } else {
            List<LineSequentialFile.Line> lines = new ArrayList<>(records.size());
            for (int i = 0; i < records.size(); i++) {
                lines.add(forms.line(records.get(i), keys.get(i)));
            }
            bytes = LineSequentialFile.write(lines);
        }
        String file = options.format().directory() + "/" + dataset.file(options.format());
        Path path = options.outDir().resolve(file);
        try {
            Files.createDirectories(path.getParent());
            Files.write(path, bytes);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
        return new Unloaded(dataset, file, path, records.size(), bytes);
    }

    /** ACCDATA is a copy of ACCTDATA: it unloads from the same rows with ACCTDATA's forms. */
    private static Dataset formsDataset(Dataset dataset) {
        if (dataset.kind() != Kind.ALIAS) {
            return dataset;
        }
        return Datasets.ALL.stream().filter(d -> d.kind() == Kind.TABLE && d.table() == dataset.table())
                .findFirst().orElseThrow();
    }

    private static SourceForms forms(Connection connection, Dataset dataset) throws SQLException {
        List<SourceForms.Form> forms = new ArrayList<>();
        try (PreparedStatement select = connection.prepareStatement("SELECT record_key, item, form FROM "
                + DataLoader.formsTable(dataset) + " WHERE dataset = ?")) {
            select.setString(1, dataset.name());
            try (ResultSet rs = select.executeQuery()) {
                while (rs.next()) {
                    forms.add(new SourceForms.Form(rs.getString(1), rs.getString(2), rs.getString(3)));
                }
            }
        }
        return new SourceForms(forms);
    }

    /** Rows in VSAM key order: text keys are COLLATE "C" (byte order), so ORDER BY matches the KSDS (L11). */
    @CobolSource(program = "TRANBKP", note = "REPRO reads the KSDS sequentially in key order")
    private static List<byte[]> tableRecords(Connection connection, Dataset dataset, RecordCodec codec,
                                             SourceForms forms, List<String> keys) throws SQLException {
        Table table = dataset.table();
        TableImage image = new TableImage(formsDataset(dataset), codec);
        String columns = table.columns().stream()
                .map(c -> c.rule() == Column.Rule.PASSWORD ? "NULL AS " + c.name() : c.name())
                .collect(Collectors.joining(", "));
        String order = table.keyColumns().stream().map(Column::name).collect(Collectors.joining(", "));
        List<byte[]> records = new ArrayList<>();
        try (PreparedStatement select = connection.prepareStatement(
                "SELECT " + columns + " FROM " + table.qualified() + " ORDER BY " + order);
             ResultSet rs = select.executeQuery()) {
            while (rs.next()) {
                Object[] row = new Object[table.columns().size()];
                for (int c = 0; c < row.length; c++) {
                    row[c] = switch (table.columns().get(c).rule()) {
                        case TEXT, TIMESTAMP, PASSWORD -> rs.getString(c + 1);
                        case NUMBER -> rs.getObject(c + 1) == null ? null : rs.getLong(c + 1);
                        case MONEY -> rs.getBigDecimal(c + 1) == null ? null : rs.getBigDecimal(c + 1).setScale(2);
                        case DATE -> rs.getObject(c + 1, LocalDate.class);
                    };
                }
                String key = table.keyColumns().stream()
                        .map(k -> String.valueOf(row[table.columns().indexOf(k)]))
                        .collect(Collectors.joining("|"));
                keys.add(key);
                records.add(image.encode(row, key, forms));
            }
        }
        return records;
    }

    /** TRANFILE seed: the empty TRANSACT is written as the placeholder record(s) it was loaded from (L32). */
    @CobolSource(program = "TRANFILE")
    private static List<byte[]> placeholderRecords(Connection connection, Dataset dataset, RecordCodec codec,
                                                   SourceForms forms, List<String> keys) throws SQLException {
        List<byte[]> rows = tableRecords(connection, dataset, codec, forms, keys);
        if (!rows.isEmpty()) {
            return rows;
        }
        TableImage image = new TableImage(dataset, codec);
        String count = forms.form(SourceForms.DATASET, SourceForms.PLACEHOLDER_RECORDS);
        int placeholders = count.equals(SourceForms.ENCODED) ? 0 : Integer.parseInt(count);
        List<byte[]> records = new ArrayList<>();
        for (int i = 1; i <= placeholders; i++) {
            keys.add(Integer.toString(i));
            records.add(image.placeholder(Integer.toString(i), forms));
        }
        return records;
    }

    /** DALYTRAN as staged for the POSTTRAN job instance, in input order; none staged writes an empty file. */
    @CobolSource(program = "CBTRN02C", paragraph = "1000-DALYTRAN-GET-NEXT")
    private static List<byte[]> stagingRecords(Connection connection, List<String> keys) throws SQLException {
        try (PreparedStatement find = connection.prepareStatement(
                "SELECT job_instance_id FROM batch.batch_job_instance WHERE job_name = ? AND job_key = ?")) {
            find.setString(1, DataLoader.STAGING_JOB_NAME);
            find.setString(2, DataLoader.STAGING_JOB_KEY);
            try (ResultSet rs = find.executeQuery()) {
                if (!rs.next()) {
                    return List.of();
                }
                return rawRecords(connection, "SELECT record_seq, raw_record FROM " + DataLoader.STAGING_TABLE
                        + " WHERE job_instance_id = " + rs.getLong(1) + " ORDER BY record_seq", null, keys);
            }
        }
    }

    private static List<byte[]> rawRecords(Connection connection, String sql, String parameter, List<String> keys)
            throws SQLException {
        List<byte[]> records = new ArrayList<>();
        try (PreparedStatement select = connection.prepareStatement(sql)) {
            if (parameter != null) {
                select.setString(1, parameter);
            }
            try (ResultSet rs = select.executeQuery()) {
                while (rs.next()) {
                    keys.add(Integer.toString(rs.getInt(1)));
                    records.add(rs.getBytes(2));
                }
            }
        }
        return records;
    }
}
