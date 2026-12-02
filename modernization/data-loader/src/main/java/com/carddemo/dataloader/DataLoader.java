package com.carddemo.dataloader;

import com.carddemo.common.cobol.record.CopybookParser;
import com.carddemo.common.cobol.record.CobolDataException;
import com.carddemo.common.cobol.record.DecodeMode;
import com.carddemo.common.cobol.record.DecodedRecord;
import com.carddemo.common.cobol.record.FieldLayout;
import com.carddemo.common.cobol.record.FixedLengthFile;
import com.carddemo.common.cobol.record.LineSequentialFile;
import com.carddemo.common.cobol.record.RawBytes;
import com.carddemo.common.cobol.record.RecordCodec;
import com.carddemo.common.cobol.record.RecordLayout;
import com.carddemo.common.cobol.record.ViewSelector;
import com.carddemo.common.traceability.CobolSource;
import com.carddemo.common.traceability.NoCobolSource;
import com.carddemo.dataloader.Dataset.Kind;
import com.carddemo.dataloader.Dataset.Table;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.sql.BatchUpdateException;
import java.sql.Connection;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.sql.Statement;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashSet;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.stream.Collectors;
import java.util.stream.IntStream;

/**
 * Loads the sample datasets into the service schemas over JDBC and reconciles them, the work the IDCAMS REPRO steps of
 * ACCTFILE, CARDFILE, CUSTFILE, XREFFILE, TCATBALF, DISCGRP, TRANTYPE, TRANCATG, TRANFILE and DUSRSECJ do on the
 * mainframe. The load runs in three phases: every file is decoded and converted first (a record that fails stops the
 * load before anything is written, naming the dataset and record number), then each schema is written in its own
 * transaction and all are committed only once every write succeeded, then the rows are read back and reconciled.
 */
@CobolSource(program = "ACCTFILE")
@CobolSource(program = "CARDFILE")
@CobolSource(program = "CUSTFILE")
@CobolSource(program = "XREFFILE")
@CobolSource(program = "TCATBALF")
@CobolSource(program = "DISCGRP")
@CobolSource(program = "TRANTYPE")
@CobolSource(program = "TRANCATG")
@CobolSource(program = "TRANFILE")
@CobolSource(program = "DUSRSECJ")
public final class DataLoader {

    /**
     * CBACT04C interest cycles applied to {@code account.accounts} (account-service V4): a ledger derived from the
     * balances, not loaded from a dataset, so it is cleared with them and the same PARM month charges again.
     */
    static final Table INTEREST_CYCLES = new Table("account", "interest_cycles", List.of(), Map.of());

    /** {@code --replace} clear order, children first: no table is cleared before one that refers to its rows. */
    static final List<Table> CLEAR_ORDER = List.of(
            Datasets.TRANSACTIONS, Datasets.TRAN_CAT_BALANCES, Datasets.CARD_XREF, Datasets.CARDS,
            Datasets.CUSTOMERS, INTEREST_CYCLES, Datasets.ACCOUNTS, Datasets.DISCLOSURE_GROUPS, Datasets.TRAN_CATEGORIES,
            Datasets.TRAN_TYPES, Datasets.USERS);

    /**
     * {@code --replace}: ledgers derived from a table, cleared just before it: the TRAN-ID idempotency rows of
     * POSTTRAN's posting APIs (s4.3, CBTRN02C 2000-POST-TRANSACTION), which a rerun would otherwise replay against
     * the reloaded data.
     */
    static final Map<Table, List<String>> DERIVED_LEDGERS = Map.of(
            Datasets.TRANSACTIONS, List.of("transaction.posting_outbox"),
            Datasets.ACCOUNTS, List.of("account.account_postings"));

    static final String WORK_TABLE = "batch.work_dataset_record";
    static final String VIEW_FIELD = "EXPORT-REC-TYPE";
    private static final java.util.regex.Pattern QUOTED = java.util.regex.Pattern.compile("(?s)'.*'");
    static final String STAGING_TABLE = "batch.dalytran_input";
    /** Each staging of DALYTRAN is a job instance of this name with key prefix + id; POSTTRAN (s4.3) reads them. */
    static final String STAGING_JOB_NAME = "POSTTRAN";
    static final String STAGING_JOB_KEY = "data-loader:DALYTRAN:";
    static final String STAGING_RUNS_TABLE = "batch.dalytran_staging";
    private static final List<String> STAGING_TEXT = List.of("DALYTRAN-ID", "DALYTRAN-TYPE-CD", "DALYTRAN-SOURCE",
            "DALYTRAN-DESC", "DALYTRAN-MERCHANT-NAME", "DALYTRAN-MERCHANT-CITY", "DALYTRAN-MERCHANT-ZIP",
            "DALYTRAN-CARD-NUM");

    /** Opens a connection as the role that owns a service schema. */
    @FunctionalInterface
    @NoCobolSource(reason = "JDBC connection per service role")
    public interface Connections {
        Connection open(String schema) throws SQLException;
    }

    /**
     * Load options.
     *
     * @param dataDir     {@code app/data}
     * @param format      which copy of the data to load
     * @param replace     clear the target tables first; without it a non-empty target stops the load
     * @param sampleUsers load USRSEC (local-only: the sample users have well-known passwords)
     */
    @NoCobolSource(reason = "loader options")
    /** {@code datasets}: names to load ({@code --dataset}); empty loads every dataset with a file. */
    public record Options(Path dataDir, SourceFormat format, boolean replace, boolean sampleUsers,
                          Set<String> datasets) {
        public Options(Path dataDir, SourceFormat format, boolean replace, boolean sampleUsers) {
            this(dataDir, format, replace, sampleUsers, Set.of());
        }
    }

    /** One decoded dataset ready to write. */
    @NoCobolSource(reason = "decoded dataset")
    record Prepared(Dataset dataset, String file, List<byte[]> records, List<Object[]> rows, Summary source,
                    String note, List<SourceForms.Form> forms) {
    }

    private final Options options;
    /** The staging job instance this run created (DALYTRAN.PS), read back by the reconciliation. */
    private long stagingInstance;
    private final Connections connections;
    private final PasswordHasher hasher;
    private final Map<String, RecordLayout> layouts = new TreeMap<>();

    public DataLoader(Options options, Connections connections) {
        this(options, connections, new PasswordHasher());
    }

    DataLoader(Options options, Connections connections, PasswordHasher hasher) {
        this.options = options;
        this.connections = connections;
        this.hasher = hasher;
    }

    /** Runs the load and returns the reconciliation; throws {@link LoadException} if the load stops. */
    public List<DatasetReport> run() {
        List<Prepared> prepared = new ArrayList<>();
        for (Dataset dataset : selected()) {
            prepared.add(prepare(dataset));
        }
        try {
            write(prepared);
        } catch (SQLException e) {
            throw new LoadException("database error: " + sqlError(e), e);
        }
        try {
            List<DatasetReport> reports = new ArrayList<>();
            for (Prepared p : prepared) {
                reports.add(reconcile(p));
            }
            return reports;
        } catch (SQLException e) {
            throw new LoadException("reconciliation read failed: " + sqlError(e), e, true);
        } catch (RuntimeException e) {
            throw new LoadException("reconciliation read failed: " + withholdValues(e), e, true);
        }
    }

    /** Datasets that have a file in the selected directory; USRSEC only with {@code --sample-users}. */
    List<Dataset> selected() {
        return Datasets.ALL.stream()
                .filter(d -> d.file(options.format()) != null)
                .filter(d -> d.table() != Datasets.USERS || options.sampleUsers())
                .filter(d -> options.datasets().isEmpty() || options.datasets().contains(d.name()))
                .toList();
    }

    // ---- phase 1: decode and convert -------------------------------------------------------------------------

    Prepared prepare(Dataset dataset) {
        String file = options.format().directory() + "/" + dataset.file(options.format());
        Path path = options.dataDir().resolve(file);
        if (!Files.isRegularFile(path)) {
            throw new LoadException(dataset.name() + ": source file " + path + " not found");
        }
        RecordCodec codec = codec(dataset);
        List<LineSequentialFile.Line> lines = read(dataset, path, codec.layout().length());
        List<byte[]> records = lines.stream().map(LineSequentialFile.Line::record).toList();
        Prepared prepared = switch (dataset.kind()) {
            case TABLE, ALIAS -> prepareTable(dataset, file, codec, records);
            case WORK -> prepareWork(dataset, file, codec, records);
            case STAGING -> prepareStaging(dataset, file, codec, records);
            case NOT_DATA -> prepareNotData(dataset, file, codec, records);
        };
        return withForms(prepared, lines);
    }

    /**
     * Adds the ASCII line framing to the observed source forms and keeps the rows to store (s3.4: the unloader writes
     * the file back from the table and these forms).
     */
    private Prepared withForms(Prepared p, List<LineSequentialFile.Line> lines) {
        Map<String, Map<String, String>> observed = new LinkedHashMap<>();
        for (SourceForms.Form form : p.forms()) {
            observed.computeIfAbsent(form.recordKey(), k -> new LinkedHashMap<>()).put(form.item(), form.form());
        }
        if (options.format() == SourceFormat.ASCII) {
            List<String> keys = p.dataset().table() != null && p.dataset().kind() != Kind.NOT_DATA
                    ? recordKeys(p) : IntStream.rangeClosed(1, lines.size()).mapToObj(Integer::toString).toList();
            for (int i = 0; i < lines.size(); i++) {
                observed.computeIfAbsent(keys.get(i), k -> new LinkedHashMap<>()).putAll(SourceForms.framing(lines.get(i)));
            }
        }
        List<SourceForms.Form> forms = new ArrayList<>(SourceForms.compress(observed));
        forms.add(new SourceForms.Form(SourceForms.DATASET, SourceForms.SOURCE_FORMAT, options.format().name()));
        if (p.dataset().kind() == Kind.NOT_DATA && !p.records().isEmpty()) {
            forms.add(new SourceForms.Form(SourceForms.DATASET, SourceForms.PLACEHOLDER_RECORDS,
                    Integer.toString(p.records().size())));
        }
        return new Prepared(p.dataset(), p.file(), p.records(), p.rows(), p.source(), p.note(), forms);
    }

    /** Keys of the source records in file order. */
    private List<String> recordKeys(Prepared p) {
        RecordCodec codec = codec(p.dataset());
        return p.records().stream().map(r -> keyOf(p.dataset().table(), codec.decode(r))).toList();
    }

    private List<LineSequentialFile.Line> read(Dataset dataset, Path path, int lrecl) {
        try {
            byte[] data = Files.readAllBytes(path);
            if (options.format() == SourceFormat.EBCDIC) {
                return FixedLengthFile.split(data, lrecl).stream()
                        .map(r -> new LineSequentialFile.Line(r, lrecl, new byte[0])).toList();
            }
            return LineSequentialFile.read(data, lrecl);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        } catch (IllegalArgumentException e) {
            throw new LoadException(dataset.name() + ": " + e.getMessage(), e);
        }
    }

    private Prepared prepareTable(Dataset dataset, String file, RecordCodec codec, List<byte[]> records) {
        Table table = dataset.table();
        List<Object[]> rows = new ArrayList<>(records.size());
        Set<String> keys = new LinkedHashSet<>();
        Map<String, BigDecimal> totals = zeroTotals(table);
        TableImage image = new TableImage(dataset, codec);
        List<SourceForms.Form> forms = new ArrayList<>();
        for (int i = 0; i < records.size(); i++) {
            int recordNumber = i + 1;
            Object[] row;
            String key;
            try {
                DecodedRecord decoded = codec.decode(records.get(i));
                key = keyOf(table, decoded);
                row = convert(table, decoded, key);
                String recordKey = key;
                image.observe(row, key, records.get(i))
                        .forEach((item, form) -> forms.add(new SourceForms.Form(recordKey, item, form)));
            } catch (RuntimeException e) {
                throw rejected(dataset, recordNumber, e);
            }
            if (!keys.add(key)) {
                throw new LoadException(dataset.name() + " record " + recordNumber + ": duplicate key " + key
                        + " (VSAM status 22)");
            }
            for (int c = 0; c < table.columns().size(); c++) {
                if (table.columns().get(c).rule() == Column.Rule.MONEY) {
                    totals.merge(table.columns().get(c).name(), (BigDecimal) row[c], BigDecimal::add);
                }
            }
            rows.add(row);
        }
        List<Integer> keyIndexes = IntStream.range(0, table.columns().size())
                .filter(c -> table.columns().get(c).key()).boxed().toList();
        rows.sort((a, b) -> {
            for (int c : keyIndexes) {
                @SuppressWarnings("unchecked")
                int order = ((Comparable<Object>) a[c]).compareTo(b[c]);
                if (order != 0) {
                    return order;
                }
            }
            return 0;
        });
        String note = dataset.kind() == Kind.ALIAS
                ? "byte-identical copy of the ACCTFILE input; reconciled against " + table.qualified() + ", not loaded twice"
                : null;
        return new Prepared(dataset, file, records, rows, new Summary(records.size(), keys, totals, null), note, forms);
    }

    private Prepared prepareWork(Dataset dataset, String file, RecordCodec codec, List<byte[]> records) {
        Set<String> keys = new LinkedHashSet<>();
        Map<String, BigDecimal> totals = zeroTotals(dataset.work());
        Dataset.Work work = dataset.work();
        List<byte[]> stored = new ArrayList<>(records.size());
        int zeroed = 0;
        for (int i = 0; i < records.size(); i++) {
            byte[] record = records.get(i);
            try {
                DecodedRecord decoded = codec.decode(record);
                accumulate(work, i + 1, decoded, keys, totals);
                String type = work.discarded().isEmpty() ? null : decoded.getString(VIEW_FIELD);
                if (type != null && !work.views().containsKey(type)) {
                    throw new IllegalArgumentException(VIEW_FIELD + " '" + type + "' is not a known record type");
                }
                if (type != null && work.discarded().containsKey(type)) {
                    FieldLayout field = codec.layout().field(work.discarded().get(type), Set.of(work.views().get(type)));
                    record = record.clone();
                    Arrays.fill(record, field.offset(), field.offset() + field.length(), (byte) 0);
                    zeroed++;
                }
            } catch (RuntimeException e) {
                throw rejected(dataset, i + 1, e);
            }
            stored.add(record);
        }
        String note = "raw " + options.format() + " records, dataset " + work.dataset();
        if (zeroed > 0) {
            note += "; " + String.join(", ", work.discarded().values()) + " zeroed in " + zeroed
                    + " records before storing (d-cvv-storage = drop-cvv)";
        }
        return new Prepared(dataset, file, stored, List.of(), new Summary(records.size(), keys, totals,
                digest(stored)), note, List.of());
    }

    /**
     * DALYTRAN rows for {@code batch.dalytran_input}: the 350 bytes as read plus typed columns. Numeric fields whose
     * bytes are not numeric stage as NULL (copybook-to-schema, CVTRA06Y) so CBTRN02C can still reject the record.
     */
    @CobolSource(program = "CBTRN02C", paragraph = "1000-DALYTRAN-GET-NEXT")
    private Prepared prepareStaging(Dataset dataset, String file, RecordCodec codec, List<byte[]> records) {
        Set<String> keys = new LinkedHashSet<>();
        Map<String, BigDecimal> totals = zeroTotals(dataset.work());
        List<Object[]> rows = new ArrayList<>(records.size());
        for (int i = 0; i < records.size(); i++) {
            try {
                DecodedRecord decoded = codec.decode(records.get(i), DecodeMode.LENIENT);
                String id = FieldRules.text(decoded.getString("DALYTRAN-ID"), "DALYTRAN-ID");
                keys.add((i + 1) + "|" + (id == null ? "" : id));
                Object amt = decoded.get("DALYTRAN-AMT") instanceof RawBytes ? null : FieldRules.money(decoded, "DALYTRAN-AMT");
                if (amt != null) {
                    totals.merge("dalytran_amt", (BigDecimal) amt, BigDecimal::add);
                }
                List<Object> row = new ArrayList<>(List.of(i + 1, records.get(i)));
                for (String field : STAGING_TEXT.subList(0, 2)) {
                    row.add(FieldRules.text(decoded.getString(field), field));
                }
                row.add(decoded.get("DALYTRAN-CAT-CD") instanceof RawBytes ? null : FieldRules.number(decoded, "DALYTRAN-CAT-CD"));
                for (String field : STAGING_TEXT.subList(2, 4)) {
                    row.add(FieldRules.text(decoded.getString(field), field));
                }
                row.add(amt);
                row.add(decoded.get("DALYTRAN-MERCHANT-ID") instanceof RawBytes ? null
                        : FieldRules.number(decoded, "DALYTRAN-MERCHANT-ID"));
                for (String field : STAGING_TEXT.subList(4, 8)) {
                    row.add(FieldRules.text(decoded.getString(field), field));
                }
                row.add(decoded.getString("DALYTRAN-ORIG-TS"));
                row.add(decoded.getString("DALYTRAN-PROC-TS"));
                rows.add(row.toArray());
            } catch (RuntimeException e) {
                throw rejected(dataset, i + 1, e);
            }
        }
        String note = "raw " + options.format() + " records + typed columns, new job instance " + STAGING_JOB_NAME + "/"
                + STAGING_JOB_KEY + "<id> (POSTTRAN input, s4.3)";
        return new Prepared(dataset, file, records, rows, new Summary(records.size(), keys, totals, digest(records)), note,
                List.of());
    }

    /** L32: every field but FILLER is LOW-VALUES; REPRO of such a record would load a TRAN-ID of x'00's. */
    private Prepared prepareNotData(Dataset dataset, String file, RecordCodec codec, List<byte[]> records) {
        RecordLayout layout = codec.layout();
        TableImage image = new TableImage(dataset, codec);
        List<SourceForms.Form> forms = new ArrayList<>();
        for (int i = 0; i < records.size(); i++) {
            byte[] record = records.get(i);
            String recordKey = Integer.toString(i + 1);
            image.observePlaceholder(record).forEach((item, form) -> forms.add(new SourceForms.Form(recordKey, item, form)));
            for (FieldLayout field : layout.fields()) {
                if (field.isFiller()) {
                    continue;
                }
                for (int b = field.offset(); b < field.offset() + field.length(); b++) {
                    if (record[b] != 0) {
                        throw new LoadException(dataset.name() + " record " + (i + 1) + ": field " + field.name()
                                + " is not LOW-VALUES; expected the empty placeholder record (L32)");
                    }
                }
            }
        }
        String note = records.size() + " placeholder record(s), LOW-VALUES in every field but FILLER, no data (L32): "
                + dataset.table().qualified() + " starts empty";
        return new Prepared(dataset, file, records, List.of(), new Summary(records.size(), Set.of(), Map.of(), null),
                note, forms);
    }

    private static LoadException rejected(Dataset dataset, int recordNumber, RuntimeException e) {
        return new LoadException(dataset.name() + " record " + recordNumber + ": " + withholdValues(e), e);
    }

    /** Decoder errors quote the field's bytes (an SSN, a card number); the field name and offset are enough. */
    /**
     * The first line of the server error and its SQLState. The driver's batch message echoes every bound value and
     * PostgreSQL's detail lines show the failing row, in whatever language the driver or server uses, so neither is kept.
     */
    static String sqlError(SQLException e) {
        SQLException cause = e instanceof BatchUpdateException ? e.getNextException() : e;
        String message = cause == null || cause.getMessage() == null ? "batch insert failed"
                : cause.getMessage().lines().findFirst().orElse("").strip();
        String state = (cause == null ? e : cause).getSQLState();
        return state == null ? message : message + " (SQLState " + state + ")";
    }

    static String withholdValues(RuntimeException e) {
        return e instanceof CobolDataException ? QUOTED.matcher(e.getMessage()).replaceAll("(value withheld)")
                : e.getMessage();
    }

    private Object[] convert(Table table, DecodedRecord decoded, String key) {
        List<Column> columns = table.columns();
        Object[] row = new Object[columns.size() + table.constants().size()];
        for (int c = 0; c < columns.size(); c++) {
            Column column = columns.get(c);
            row[c] = column.rule() == Column.Rule.PASSWORD
                    ? password(decoded.getString(column.field()), column.field(), key) : value(column, decoded, key);
        }
        int c = columns.size();
        for (Object constant : table.constants().values()) {
            row[c++] = constant;
        }
        return row;
    }

    /** The stored value of a non-password column (rules K, T, N, M, D, S). */
    static Object value(Column column, DecodedRecord decoded, String key) {
        String field = column.field();
        return switch (column.rule()) {
            case TEXT -> column.key() ? FieldRules.key(decoded.getString(field), field)
                    : FieldRules.text(decoded.getString(field), field);
            case NUMBER -> FieldRules.number(decoded, field);
            case MONEY -> FieldRules.money(decoded, field);
            case DATE -> FieldRules.date(decoded.getString(field), field, key);
            case TIMESTAMP -> decoded.getString(field);
            case PASSWORD -> throw new IllegalArgumentException("a password is hashed, not read back");
        };
    }

    private String password(String clearText, String field, String key) {
        if (clearText.isBlank() || clearText.indexOf('\0') >= 0) {
            throw new LoadException("key " + key + " field " + field + ": password is blank");
        }
        return hasher.hash(clearText);
    }

    static String keyOf(Table table, DecodedRecord decoded) {
        return table.keyColumns().stream()
                .map(c -> c.rule() == Column.Rule.NUMBER
                        ? Long.toString(FieldRules.number(decoded, c.field()))
                        : FieldRules.key(decoded.getString(c.field()), c.field()))
                .collect(Collectors.joining("|"));
    }

    private static void accumulate(Dataset.Work work, int recordNumber, DecodedRecord decoded, Set<String> keys,
                                   Map<String, BigDecimal> totals) {
        StringBuilder key = new StringBuilder().append(recordNumber);
        for (String field : work.keyFields()) {
            key.append('|').append(String.valueOf(decoded.get(field)).stripTrailing());
        }
        keys.add(key.toString());
        work.totals().forEach((name, field) -> {
            if (decoded.values().containsKey(field)) {
                totals.merge(name, decoded.getDecimal(field), BigDecimal::add);
            }
        });
    }

    private static Map<String, BigDecimal> zeroTotals(Table table) {
        Map<String, BigDecimal> totals = new LinkedHashMap<>();
        table.moneyColumns().forEach(c -> totals.put(c.name(), BigDecimal.ZERO.setScale(2)));
        return totals;
    }

    private static Map<String, BigDecimal> zeroTotals(Dataset.Work work) {
        Map<String, BigDecimal> totals = new TreeMap<>();
        work.totals().keySet().forEach(name -> totals.put(name, BigDecimal.ZERO.setScale(2)));
        return totals;
    }

    // ---- phase 2: write --------------------------------------------------------------------------------------

    private void write(List<Prepared> prepared) throws SQLException {
        Map<String, Connection> open = new LinkedHashMap<>();
        Exception failure = null;
        try {
            for (String schema : schemas(prepared)) {
                Connection connection = connections.open(schema);
                connection.setAutoCommit(false);
                open.put(schema, connection);
            }
            clearOrCheckEmpty(prepared, open);
            for (Prepared p : prepared) {
                switch (p.dataset().kind()) {
                    case TABLE -> insertRows(open.get(p.dataset().table().schema()), p);
                    case WORK -> insertWork(open.get("batch"), p);
                    case STAGING -> insertStaging(open.get("batch"), p);
                    case ALIAS, NOT_DATA -> {
                    }
                }
                insertForms(open.get(p.dataset().table() != null && p.dataset().kind() != Kind.STAGING
                        && p.dataset().kind() != Kind.WORK ? p.dataset().table().schema() : "batch"), p);
            }
            List<String> committed = new ArrayList<>();
            for (Map.Entry<String, Connection> entry : open.entrySet()) {
                try {
                    entry.getValue().commit();
                } catch (SQLException e) {
                    // A failed commit may still have been applied (e.g. the connection dropped before the ack).
                    throw new LoadException("commit of schema " + entry.getKey() + " failed, outcome unknown, after "
                            + committed + " committed: " + sqlError(e), e, true);
                }
                committed.add(entry.getKey());
            }
        } catch (SQLException | RuntimeException e) {
            failure = e;
            for (Connection connection : open.values()) {
                try {
                    connection.rollback();
                } catch (SQLException rollback) {
                    e.addSuppressed(rollback);
                }
            }
            throw e;
        } finally {
            // A close failure after the commits must not replace the outcome (committed or not) being reported.
            for (Connection connection : open.values()) {
                try {
                    connection.close();
                } catch (SQLException close) {
                    if (failure != null) {
                        failure.addSuppressed(close);
                    }
                }
            }
        }
    }

    private static Set<String> schemas(List<Prepared> prepared) {
        Set<String> schemas = new LinkedHashSet<>();
        for (Prepared p : prepared) {
            schemas.add(p.dataset().table() == null ? "batch" : p.dataset().table().schema());
        }
        return schemas;
    }

    /** {@code --replace}: clears every table and work dataset this run writes, children first (L27). */
    private void clearOrCheckEmpty(List<Prepared> prepared, Map<String, Connection> open) throws SQLException {
        Set<Table> tables = new HashSet<>();
        List<String> workDatasets = new ArrayList<>();
        for (Prepared p : prepared) {
            switch (p.dataset().kind()) {
                case TABLE, NOT_DATA -> tables.add(p.dataset().table());
                case WORK -> workDatasets.add(p.dataset().work().dataset());
                case STAGING -> clearOrCheckStaging(open.get("batch"));
                case ALIAS -> {
                }
            }
        }
        for (String dataset : workDatasets) {
            Connection connection = open.get("batch");
            if (options.replace()) {
                try (PreparedStatement delete = connection.prepareStatement(
                        "DELETE FROM " + WORK_TABLE + " WHERE dataset = ?")) {
                    delete.setString(1, dataset);
                    delete.executeUpdate();
                }
            } else if (count(connection, "SELECT count(*) FROM " + WORK_TABLE + " WHERE dataset = ?", dataset) > 0) {
                throw notEmpty(WORK_TABLE + " dataset " + dataset);
            }
        }
        // TRANFILE seeds TRANSACT empty; the ASCII copy has no seed file, so every load that writes the
        // transaction schema resets it too (balances and posted transactions stay consistent).
        if (open.containsKey(Datasets.TRANSACTIONS.schema())) {
            tables.add(Datasets.TRANSACTIONS);
        }
        if (tables.contains(Datasets.ACCOUNTS)) {
            tables.add(INTEREST_CYCLES);
        }
        for (Table table : CLEAR_ORDER) {
            if (!tables.contains(table)) {
                continue;
            }
            Connection connection = open.get(table.schema());
            for (String ledger : DERIVED_LEDGERS.getOrDefault(table, List.of())) {
                if (options.replace()) {
                    try (Statement truncate = connection.createStatement()) {
                        truncate.execute("TRUNCATE TABLE " + ledger);
                    }
                } else if (count(connection, "SELECT count(*) FROM " + ledger, null) > 0) {
                    throw notEmpty(ledger);
                }
            }
            if (options.replace()) {
                try (Statement truncate = connection.createStatement()) {
                    truncate.execute("TRUNCATE TABLE " + table.qualified() + " RESTART IDENTITY");
                }
            } else if (count(connection, "SELECT count(*) FROM " + table.qualified(), null) > 0) {
                throw notEmpty(table.qualified());
            }
        }
    }

    /**
     * {@code --replace} clears every staging of DALYTRAN, its {@code batch.dalytran_rejects} rows included (FK ON DELETE
     * CASCADE); without it the load stages a new instance next to the earlier ones (the next business day).
     */
    private void clearOrCheckStaging(Connection connection) throws SQLException {
        if (options.replace()) {
            try (PreparedStatement input = connection.prepareStatement("DELETE FROM " + STAGING_TABLE);
                 PreparedStatement runs = connection.prepareStatement("DELETE FROM " + STAGING_RUNS_TABLE)) {
                input.executeUpdate();
                runs.executeUpdate();
            }
        }
    }

    /**
     * A new POSTTRAN job instance for this staging of DALYTRAN.PS, recorded in {@code batch.dalytran_staging} with its
     * load time and code page, so each business day is staged next to the earlier ones.
     */
    static long newStagingJob(Connection connection, SourceFormat format) throws SQLException {
        long job;
        try (PreparedStatement next = connection.prepareStatement("SELECT nextval('batch.batch_job_instance_seq')");
             ResultSet rs = next.executeQuery()) {
            rs.next();
            job = rs.getLong(1);
        }
        try (PreparedStatement insert = connection.prepareStatement("INSERT INTO batch.batch_job_instance "
                + "(job_instance_id, version, job_name, job_key) VALUES (?, 0, ?, ?)")) {
            insert.setLong(1, job);
            insert.setString(2, STAGING_JOB_NAME);
            insert.setString(3, STAGING_JOB_KEY + job);
            insert.executeUpdate();
        }
        try (PreparedStatement insert = connection.prepareStatement(
                "INSERT INTO " + STAGING_RUNS_TABLE + " (job_instance_id, code_page) VALUES (?, ?)")) {
            insert.setLong(1, job);
            insert.setString(2, format.name());
            insert.executeUpdate();
        }
        return job;
    }

    private void insertStaging(Connection connection, Prepared p) throws SQLException {
        long job = newStagingJob(connection, options.format());
        stagingInstance = job;
        try (PreparedStatement insert = connection.prepareStatement("INSERT INTO " + STAGING_TABLE
                + " (job_instance_id, record_seq, raw_record, dalytran_id, type_cd, cat_cd, source, description, amt,"
                + " merchant_id, merchant_name, merchant_city, merchant_zip, card_num, orig_ts, proc_ts)"
                + " VALUES (" + String.join(", ", Collections.nCopies(16, "?")) + ")")) {
            for (Object[] row : p.rows()) {
                insert.setLong(1, job);
                for (int c = 0; c < row.length; c++) {
                    insert.setObject(c + 2, row[c]);
                }
                insert.addBatch();
            }
            insert.executeBatch();
        }
    }

    private static LoadException notEmpty(String target) {
        return new LoadException(target + " is not empty; rerun with --replace to reload it");
    }

    private static void insertRows(Connection connection, Prepared p) throws SQLException {
        Table table = p.dataset().table();
        List<String> names = new ArrayList<>(table.columns().stream().map(Column::name).toList());
        names.addAll(table.constants().keySet());
        String sql = "INSERT INTO " + table.qualified() + " (" + String.join(", ", names) + ") VALUES ("
                + String.join(", ", Collections.nCopies(names.size(), "?")) + ")";
        try (PreparedStatement insert = connection.prepareStatement(sql)) {
            for (Object[] row : p.rows()) {
                for (int c = 0; c < row.length; c++) {
                    insert.setObject(c + 1, row[c]);
                }
                insert.addBatch();
            }
            insert.executeBatch();
        }
    }

    /** Replaces the dataset's {@code load_source_form} rows in the schema that owns its records. */
    private static void insertForms(Connection connection, Prepared p) throws SQLException {
        try (PreparedStatement delete = connection.prepareStatement(
                "DELETE FROM " + formsTable(p.dataset()) + " WHERE dataset = ?")) {
            delete.setString(1, p.dataset().name());
            delete.executeUpdate();
        }
        try (PreparedStatement insert = connection.prepareStatement("INSERT INTO " + formsTable(p.dataset())
                + " (dataset, record_key, item, form) VALUES (?, ?, ?, ?)")) {
            for (SourceForms.Form form : p.forms()) {
                insert.setString(1, p.dataset().name());
                insert.setString(2, form.recordKey());
                insert.setString(3, form.item());
                insert.setString(4, form.form());
                insert.addBatch();
            }
            insert.executeBatch();
        }
    }

    /** {@code <schema>.load_source_form} of the schema that owns the dataset's records (s3.4, V3 / batch V6). */
    static String formsTable(Dataset dataset) {
        return (dataset.table() == null ? "batch" : dataset.table().schema()) + ".load_source_form";
    }

    private static void insertWork(Connection connection, Prepared p) throws SQLException {
        try (PreparedStatement insert = connection.prepareStatement(
                "INSERT INTO " + WORK_TABLE + " (dataset, record_seq, record) VALUES (?, ?, ?)")) {
            for (int i = 0; i < p.records().size(); i++) {
                insert.setString(1, p.dataset().work().dataset());
                insert.setInt(2, i + 1);
                insert.setBytes(3, p.records().get(i));
                insert.addBatch();
            }
            insert.executeBatch();
        }
    }

    // ---- phase 3: reconcile ----------------------------------------------------------------------------------

    private DatasetReport reconcile(Prepared p) throws SQLException {
        Dataset dataset = p.dataset();
        if (dataset.kind() == Kind.WORK) {
            try (Connection connection = connections.open("batch")) {
                return new DatasetReport(dataset.name(), p.file(), WORK_TABLE + " " + dataset.work().dataset(),
                        dataset.kind(), p.source(), readWork(connection, dataset), 0, p.note());
            }
        }
        if (dataset.kind() == Kind.STAGING) {
            try (Connection connection = connections.open("batch")) {
                return new DatasetReport(dataset.name(), p.file(), STAGING_TABLE, dataset.kind(), p.source(),
                        readStaging(connection, stagingInstance), 0, p.note());
            }
        }
        Table table = dataset.table();
        try (Connection connection = connections.open(table.schema())) {
            return new DatasetReport(dataset.name(), p.file(), table.qualified(), dataset.kind(), p.source(),
                    readTable(connection, table, dataset.kind() == Kind.NOT_DATA), 0, p.note());
        }
    }

    /** Reads keys and control totals back with SQL, independently of the rows the loader built. */
    static Summary readTable(Connection connection, Table table, boolean countOnly) throws SQLException {
        long count = count(connection, "SELECT count(*) FROM " + table.qualified(), null);
        Set<String> keys = new LinkedHashSet<>();
        List<Column> keyColumns = table.keyColumns();
        try (Statement statement = connection.createStatement();
             ResultSet rs = statement.executeQuery("SELECT " + keyColumns.stream().map(Column::name)
                     .collect(Collectors.joining(", ")) + " FROM " + table.qualified())) {
            while (rs.next()) {
                keys.add(IntStream.rangeClosed(1, keyColumns.size()).mapToObj(i -> {
                    try {
                        return keyColumns.get(i - 1).rule() == Column.Rule.NUMBER
                                ? Long.toString(rs.getLong(i)) : rs.getString(i);
                    } catch (SQLException e) {
                        throw new IllegalStateException(e);
                    }
                }).collect(Collectors.joining("|")));
            }
        }
        Map<String, BigDecimal> totals = new LinkedHashMap<>();
        if (!countOnly) {
            for (Column money : table.moneyColumns()) {
                try (Statement statement = connection.createStatement();
                     ResultSet rs = statement.executeQuery("SELECT coalesce(sum(" + money.name() + "), 0) FROM "
                             + table.qualified())) {
                    rs.next();
                    totals.put(money.name(), rs.getBigDecimal(1).setScale(2));
                }
            }
        }
        return new Summary(count, keys, totals, null);
    }

    /** Reads the stored records back and decodes them with the same codec as the source file. */
    private Summary readWork(Connection connection, Dataset dataset) throws SQLException {
        RecordCodec codec = codec(dataset);
        List<byte[]> records = new ArrayList<>();
        try (PreparedStatement select = connection.prepareStatement(
                "SELECT record FROM " + WORK_TABLE + " WHERE dataset = ? ORDER BY record_seq")) {
            select.setString(1, dataset.work().dataset());
            try (ResultSet rs = select.executeQuery()) {
                while (rs.next()) {
                    records.add(rs.getBytes(1));
                }
            }
        }
        Set<String> keys = new LinkedHashSet<>();
        Map<String, BigDecimal> totals = zeroTotals(dataset.work());
        for (int i = 0; i < records.size(); i++) {
            accumulate(dataset.work(), i + 1, codec.decode(records.get(i)), keys, totals);
        }
        return new Summary(records.size(), keys, totals, digest(records));
    }

    /** Reads the staged rows back with SQL: count, (record_seq, DALYTRAN-ID) keys, sum(amt) and the raw bytes. */
    private static Summary readStaging(Connection connection, long job) throws SQLException {
        Set<String> keys = new LinkedHashSet<>();
        List<byte[]> records = new ArrayList<>();
        BigDecimal amt = BigDecimal.ZERO.setScale(2);
        try (PreparedStatement select = connection.prepareStatement("SELECT record_seq, coalesce(dalytran_id, ''), amt,"
                + " raw_record FROM " + STAGING_TABLE + " WHERE job_instance_id = ? ORDER BY record_seq")) {
            select.setLong(1, job);
            try (ResultSet rs = select.executeQuery()) {
                while (rs.next()) {
                    keys.add(rs.getInt(1) + "|" + rs.getString(2));
                    if (rs.getBigDecimal(3) != null) {
                        amt = amt.add(rs.getBigDecimal(3));
                    }
                    records.add(rs.getBytes(4));
                }
            }
        }
        return new Summary(records.size(), keys, new TreeMap<>(Map.of("dalytran_amt", amt)), digest(records));
    }

    private static long count(Connection connection, String sql, String parameter) throws SQLException {
        try (PreparedStatement statement = connection.prepareStatement(sql)) {
            if (parameter != null) {
                statement.setString(1, parameter);
            }
            try (ResultSet rs = statement.executeQuery()) {
                rs.next();
                return rs.getLong(1);
            }
        }
    }

    // ---- shared ----------------------------------------------------------------------------------------------

    private RecordCodec codec(Dataset dataset) {
        return codec(dataset, options.dataDir(), options.format(), layouts);
    }

    /** The dataset's record codec in {@code format}'s code page; layouts are parsed once per {@code cache}. */
    static RecordCodec codec(Dataset dataset, Path dataDir, SourceFormat format, Map<String, RecordLayout> cache) {
        RecordLayout layout;
        try {
            layout = cache.computeIfAbsent(dataset.copybook() + "/" + dataset.record(),
                    k -> CopybookParser.parse(copybook(dataDir, dataset.copybook()), dataset.record()));
        } catch (IllegalArgumentException e) {
            throw new LoadException(dataset.name() + ": copybook " + dataset.copybook() + " record " + dataset.record()
                    + ": " + e.getMessage(), e);
        }
        RecordCodec codec = RecordCodec.of(layout, format.codePage());
        if (dataset.work() != null && !dataset.work().views().isEmpty()) {
            codec = codec.withViews(ViewSelector.byField(VIEW_FIELD, dataset.work().views()));
        }
        return codec;
    }

    private static String copybook(Path dataDir, String name) {
        Path cpy = dataDir.toAbsolutePath().normalize().resolveSibling("cpy");
        for (String candidate : List.of(name + ".cpy", name + ".CPY")) {
            Path path = cpy.resolve(candidate);
            if (Files.isRegularFile(path)) {
                try {
                    return Files.readString(path, StandardCharsets.ISO_8859_1);
                } catch (IOException e) {
                    throw new UncheckedIOException(e);
                }
            }
        }
        throw new LoadException("copybook " + name + " not found under " + cpy);
    }

    private static String digest(List<byte[]> records) {
        try {
            MessageDigest sha = MessageDigest.getInstance("SHA-256");
            records.forEach(sha::update);
            return HexFormat.of().formatHex(sha.digest());
        } catch (NoSuchAlgorithmException e) {
            throw new IllegalStateException(e);
        }
    }
}
