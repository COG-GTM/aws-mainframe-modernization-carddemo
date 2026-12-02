package com.carddemo.dataloader;

import com.carddemo.common.cobol.record.CobolDataException;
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
import java.nio.ByteBuffer;
import java.nio.channels.SeekableByteChannel;
import java.nio.file.DirectoryStream;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.NoSuchFileException;
import java.nio.file.OpenOption;
import java.nio.file.Path;
import java.nio.file.SecureDirectoryStream;
import java.nio.file.StandardCopyOption;
import java.nio.file.StandardOpenOption;
import java.nio.file.attribute.FileAttribute;
import java.nio.file.attribute.PosixFilePermissions;
import java.sql.Connection;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.sql.Statement;
import java.time.LocalDate;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.UUID;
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
    /** {@code outputs}: unload {@link Datasets#BATCH_OUTPUTS} (no source forms, canonical encoding) instead. */
    public record Options(Path dataDir, SourceFormat format, boolean sampleUsers, Path outDir, boolean outputs) {

        public Options(Path dataDir, SourceFormat format, boolean sampleUsers, Path outDir) {
            this(dataDir, format, sampleUsers, outDir, false);
        }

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
    static final String LOCK_TIMEOUT = "30s";

    @CobolSource(program = "TRANBKP")
    public List<Unloaded> run() {
        Map<String, Connection> open = new LinkedHashMap<>();
        try {
            List<Unloaded> unloaded = new ArrayList<>();
            Map<String, java.util.Set<String>> tables = tablesBySchema(selected());
            for (String schema : tables.keySet()) {
                Connection connection = connections.open(schema);
                // one snapshot per schema: rows and their source forms from the same committed load
                connection.setAutoCommit(false);
                connection.setTransactionIsolation(Connection.TRANSACTION_REPEATABLE_READ);
                connection.setReadOnly(true);
                open.put(schema, connection);
                try (Statement set = connection.createStatement()) {
                    // a --replace holds truncate locks across schemas: give up rather than wait on it forever
                    set.execute("SET lock_timeout = '" + LOCK_TIMEOUT + "'");
                }
            }
            // lock before the snapshot (a TRUNCATE committed after it would read as an empty table), in the
            // --replace clear order so the two never wait on each other
            List<String> order = new ArrayList<>(DataLoader.CLEAR_ORDER.stream().map(Table::qualified).toList());
            tables.values().forEach(set -> set.stream().filter(t -> !order.contains(t)).forEach(order::add));
            for (String table : order) {
                String schema = table.substring(0, table.indexOf('.'));
                if (tables.getOrDefault(schema, java.util.Set.of()).contains(table)) {
                    try (Statement lock = open.get(schema).createStatement()) {
                        lock.execute("LOCK TABLE " + table + " IN ACCESS SHARE MODE");
                    }
                }
            }
            for (Dataset dataset : selected()) {
                String schema = dataset.table() == null ? "batch" : dataset.table().schema();
                unloaded.add(unload(dataset, open.get(schema)));
            }
            // release the snapshot locks before touching the filesystem: a stalled write must not hold up a --replace
            closeAll(open);
            // every read succeeded: only now replace files, so a failed unload leaves none half-written
            for (Unloaded u : unloaded) {
                write(u.path(), u.bytes());
            }
            return unloaded;
        } catch (SQLException e) {
            throw new LoadException("unload read failed: " + DataLoader.sqlError(e), e);
        } finally {
            closeAll(open);
        }
    }

    private static void closeAll(Map<String, Connection> open) {
        for (Connection connection : open.values()) {
            try {
                connection.close();
            } catch (SQLException ignored) {
                // read-only: nothing to lose
            }
        }
        open.clear();
    }

    /** The tables each schema's unload reads, schema-qualified. */
    private static Map<String, java.util.Set<String>> tablesBySchema(List<Dataset> datasets) {
        Map<String, java.util.Set<String>> tables = new LinkedHashMap<>();
        for (Dataset d : datasets) {
            String schema = d.table() == null ? "batch" : d.table().schema();
            java.util.Set<String> set = tables.computeIfAbsent(schema, k -> new java.util.TreeSet<>());
            set.add(DataLoader.formsTable(d));
            switch (d.kind()) {
                case TABLE, ALIAS, NOT_DATA -> set.add(d.table().qualified());
                case WORK -> set.add(DataLoader.WORK_TABLE);
                case STAGING -> {
                    set.add(DataLoader.STAGING_TABLE);
                    set.add("batch.batch_job_instance");
                }
            }
        }
        return tables;
    }

    /** The datasets {@link DataLoader} loads for the same options. */
    List<Dataset> selected() {
        return (options.outputs() ? Datasets.BATCH_OUTPUTS : Datasets.ALL).stream()
                .filter(d -> d.file(options.format()) != null)
                .filter(d -> d.table() != Datasets.USERS || options.sampleUsers())
                .toList();
    }

    private Unloaded unload(Dataset dataset, Connection connection) throws SQLException {
        RecordCodec codec = DataLoader.codec(dataset, options.dataDir(), options.format(), layouts);
        SourceForms forms = forms(connection, dataset);
        String loaded = forms.form(SourceForms.DATASET, SourceForms.SOURCE_FORMAT);
        boolean output = Datasets.BATCH_OUTPUTS.contains(dataset);
        if (output && !loaded.equals(SourceForms.ENCODED)) {
            throw new LoadException(dataset.name() + ": batch output has load source forms; it is never loaded");
        }
        if (output) {
            loaded = options.format().name();
        } else if (loaded.equals(SourceForms.ENCODED)) {
            throw new LoadException(dataset.name() + ": no source forms recorded (loaded before s3.4?):"
                    + " reload it with --replace, then unload");
        }
        if (!loaded.equals(options.format().name())) {
            throw new LoadException(dataset.name() + ": loaded from --source=" + loaded
                    + "; its raw records and source forms are in that code page, so unload with --source=" + loaded);
        }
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
            int width = codec.layout().length();
            for (int i = 0; i < records.size(); i++) {
                if (records.get(i).length != width) {
                    // a joined fixed-length file would hide the wrong boundary from the byte compare
                    throw new LoadException(dataset.name() + ": record " + (i + 1) + " is " + records.get(i).length
                            + " bytes, its copybook record is " + width);
                }
            }
            bytes = FixedLengthFile.join(records);
        } else {
            List<LineSequentialFile.Line> lines = new ArrayList<>(records.size());
            for (int i = 0; i < records.size(); i++) {
                // a batch output has no loaded line forms: full LRECL lines, as GnuCOBOL writes with COB_LS_FIXED
                LineSequentialFile.Line line = Datasets.BATCH_OUTPUTS.contains(dataset)
                        ? new LineSequentialFile.Line(records.get(i), records.get(i).length, new byte[] {'\n'})
                        : forms.line(records.get(i), keys.get(i));
                if (line.terminator().length == 0 && i < records.size() - 1) {
                    // only the last line of a file can end without a newline, wherever key order puts it
                    line = new LineSequentialFile.Line(line.record(), line.physicalLength(), new byte[] {'\n'});
                }
                lines.add(line);
            }
            bytes = LineSequentialFile.write(lines);
        }
        String file = options.format().directory() + "/" + dataset.file(options.format());
        Path path = options.outDir().resolve(file);
        return new Unloaded(dataset, file, path, records.size(), bytes);
    }

    /**
     * Writes a new owner-only file next to {@code path} and renames it over {@code path}: the data holds PII (SSNs,
     * card numbers). The temporary file is created and written through one exclusive, no-follow open, the format
     * directory must not be a symlink, and the rename replaces a planted symlink instead of following it.
     */
    private static void write(Path path, byte[] bytes) {
        Path dir = path.getParent();
        boolean posix = dir.getFileSystem().supportedFileAttributeViews().contains("posix");
        try {
            if (Files.isSymbolicLink(dir)) {
                throw new LoadException("--unload: " + dir.getFileName() + " is a symlink; unload to a private directory");
            }
            if (!Files.isDirectory(dir, LinkOption.NOFOLLOW_LINKS)) {
                if (posix) {
                    Files.createDirectories(dir,
                            PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rwx------")));
                } else {
                    Files.createDirectories(dir);
                }
            }
            Path tmp = dir.resolve(".unload-" + UUID.randomUUID() + ".tmp");
            Set<OpenOption> options = Set.of(StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE,
                    LinkOption.NOFOLLOW_LINKS);
            FileAttribute<?>[] ownerOnly = posix ? new FileAttribute<?>[] {
                    PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rw-------"))}
                    : new FileAttribute<?>[0];
            try (DirectoryStream<Path> parent = Files.newDirectoryStream(dir.getParent())) {
                if (parent instanceof SecureDirectoryStream<Path> secure) {
                    // openat/renameat relative to the opened --unload directory: no path is resolved twice
                    try (SecureDirectoryStream<Path> format = secure.newDirectoryStream(dir.getFileName(),
                            LinkOption.NOFOLLOW_LINKS)) {
                        Path name = tmp.getFileName();
                        try {
                            try (SeekableByteChannel out = format.newByteChannel(name, options, ownerOnly)) {
                                writeAll(out, bytes);
                            }
                            format.move(name, format, path.getFileName());
                        } finally {
                            try {
                                format.deleteFile(name);
                            } catch (NoSuchFileException e) {
                                // renamed into place
                            }
                        }
                    }
                    return;
                }
            }
            try {
                try (SeekableByteChannel out = Files.newByteChannel(tmp, options, ownerOnly)) {
                    writeAll(out, bytes);
                }
                Files.move(tmp, path, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE);
            } finally {
                Files.deleteIfExists(tmp);
            }
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    private static void writeAll(SeekableByteChannel out, byte[] bytes) throws IOException {
        ByteBuffer buffer = ByteBuffer.wrap(bytes);
        while (buffer.hasRemaining()) {
            out.write(buffer);
        }
    }

    /** ACCDATA is a copy of ACCTDATA: it unloads from the same rows and reviewed exceptions (its own forms). */
    private static Dataset formsDataset(Dataset dataset) {
        if (dataset.kind() != Kind.ALIAS) {
            return dataset;
        }
        return Datasets.ALL.stream().filter(d -> d.kind() == Kind.TABLE && d.table() == dataset.table())
                .findFirst().orElseThrow();
    }

    /**
     * A batch output's rows (TRANSACT) as ASCII records in key order, read on {@code connection}, which the caller
     * owns (transaction-service reads them under its unload-and-reset lock). {@code dataDir} is {@code app/data}.
     */
    @CobolSource(program = "TRANBKP", note = "STEP05R REPRO INFILE(FILEIN): the KSDS in key order")
    public static List<byte[]> outputRecords(Connection connection, Dataset dataset, Path dataDir)
            throws SQLException {
        if (!Datasets.BATCH_OUTPUTS.contains(dataset)) {
            throw new IllegalArgumentException(dataset.name() + " is not a batch output");
        }
        RecordCodec codec = DataLoader.codec(dataset, dataDir, SourceFormat.ASCII, new TreeMap<>());
        return tableRecords(connection, dataset, codec, SourceForms.NONE, new ArrayList<>());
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

    /**
     * Rows in VSAM key order: the key fields' bytes in the output code page, unsigned, as the KSDS orders them (L11).
     * COLLATE "C" is ASCII order, which differs from EBCDIC for mixed letters and digits ('A' < '1' in EBCDIC).
     */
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
                try {
                    records.add(image.encode(row, key, forms));
                } catch (IllegalArgumentException | CobolDataException e) {
                    // the codec's message quotes the value (PII): name the row, not the data
                    throw new LoadException(dataset.name() + " row " + keys.size() + " in key order: a stored value"
                            + " or source form does not fit its field in code page " + codec.codePage(), e);
                }
            }
        }
        Integer[] byKey = new Integer[records.size()];
        for (int i = 0; i < byKey.length; i++) {
            byKey[i] = i;
        }
        List<byte[]> keyBytes = records.stream().map(image::keyBytes).toList();
        Arrays.sort(byKey, (a, b) -> Arrays.compareUnsigned(keyBytes.get(a), keyBytes.get(b)));
        List<String> sortedKeys = Arrays.stream(byKey).map(keys::get).toList();
        List<byte[]> sorted = Arrays.stream(byKey).map(records::get).collect(Collectors.toList());
        keys.clear();
        keys.addAll(sortedKeys);
        return sorted;
    }

    /** TRANFILE seed: the empty TRANSACT is written as the placeholder record(s) it was loaded from (L32). */
    @CobolSource(program = "TRANFILE")
    private static List<byte[]> placeholderRecords(Connection connection, Dataset dataset, RecordCodec codec,
                                                   SourceForms forms, List<String> keys) throws SQLException {
        // posted rows are not the seed: the seed's FILLER forms do not describe them
        List<byte[]> rows = tableRecords(connection, dataset, codec, SourceForms.NONE, keys);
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
