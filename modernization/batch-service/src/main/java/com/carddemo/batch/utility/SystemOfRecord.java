package com.carddemo.batch.utility;

import com.carddemo.common.traceability.NoCobolSource;
import com.carddemo.dataloader.DataUnloader;
import com.carddemo.dataloader.Dataset;
import com.carddemo.dataloader.Datasets;
import com.carddemo.dataloader.LoadException;
import com.carddemo.dataloader.SourceFormat;
import com.carddemo.dataloader.TableAppender;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.sql.Connection;
import java.sql.SQLException;
import java.sql.Statement;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.core.env.Environment;
import org.springframework.stereotype.Component;

/**
 * IDCAMS {@code REPRO} into the system of record: the PostgreSQL tables of the owning services (account, card,
 * transaction), written as each schema's own role with the s3.3 conversion rules ({@link TableAppender}), the same
 * bulk load the data loader performs. Batch jobs that change a KSDS of record (COMBTRAN, CBIMPORT) use it, so the
 * online services see what the job loaded.
 */
@NoCobolSource(reason = "bulk load into the owning services' tables (architecture.md §5)")
@Component
public class SystemOfRecord {

    private final String jdbcUrl;
    private final Path copybookDir;
    private final Path secretsDir;
    private final Environment environment;

    SystemOfRecord(@Value("${spring.datasource.url}") String jdbcUrl,
                   @Value("${carddemo.batch.copybook-dir}") String copybookDir,
                   @Value("${carddemo.batch.owner-secrets-dir:}") String secretsDir, Environment environment) {
        this.jdbcUrl = jdbcUrl;
        // a String: Spring resolves a Path value as a resource, which rejects the relative ../app/cpy default
        this.copybookDir = TableAppender.checkCopybookDir(Path.of(copybookDir));
        this.secretsDir = secretsDir.isBlank() ? null : Path.of(secretsDir);
        this.environment = environment;
    }

    /** The table dataset that loads {@code table}: TRANSACT for transactions (never loaded from a sample file). */
    public static Dataset dataset(Dataset.Table table) {
        if (table == Datasets.TRANSACTIONS) {
            return Datasets.TRANSACT;
        }
        return Datasets.ALL.stream().filter(d -> d.kind() == Dataset.Kind.TABLE && d.table() == table).findFirst()
                .orElseThrow(() -> new IllegalArgumentException(table.qualified() + " has no table dataset"));
    }

    /**
     * IDCAMS {@code REPRO INFILE(<KSDS>)}: the table's rows unloaded as the dataset's records (ASCII, key order) by
     * the s3.4 unloader.
     */
    public List<byte[]> unload(Dataset.Table table) {
        Dataset dataset = dataset(table);
        Path out;
        try {
            out = Files.createTempDirectory("carddemo-unload");
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
        try {
            DataUnloader unloader = new DataUnloader(new DataUnloader.Options(dataDir(), SourceFormat.ASCII, false,
                    out, table == Datasets.TRANSACTIONS), schema -> TableAppender.connect(jdbcUrl, schema,
                    environment::getProperty, secretsDir));
            DataUnloader.Unloaded unloaded = unloader.run().stream().filter(u -> u.dataset().equals(dataset))
                    .findFirst().orElseThrow(() -> new IllegalStateException(dataset.name() + " was not unloaded"));
            return lines(unloaded.bytes(), new TableAppender(dataset, copybookDir).lrecl());
        } finally {
            deleteTree(out);
        }
    }

    /** IDCAMS {@code DELETE} of the KSDS: every row of {@code table} and the source forms of its dataset. */
    public int clear(Dataset.Table table) {
        Dataset dataset = dataset(table);
        try (Connection connection = TableAppender.connect(jdbcUrl, table.schema(), environment::getProperty,
                secretsDir); Statement delete = connection.createStatement();
             java.sql.PreparedStatement forms = connection.prepareStatement(
                     "DELETE FROM " + table.schema() + ".load_source_form WHERE dataset = ?")) {
            connection.setAutoCommit(false);
            int rows = delete.executeUpdate("DELETE FROM " + table.qualified());
            forms.setString(1, dataset.name());
            forms.executeUpdate();
            connection.commit();
            return rows;
        } catch (SQLException e) {
            throw new LoadException(table.qualified() + ": " + e.getMessage(), e, false);
        }
    }

    /** The records of a line-sequential unload, each padded with spaces to {@code lrecl}. */
    private static List<byte[]> lines(byte[] data, int lrecl) {
        List<byte[]> records = new java.util.ArrayList<>();
        int start = 0;
        for (int i = 0; i < data.length; i++) {
            if (data[i] == '\n') {
                int end = i > start && data[i - 1] == '\r' ? i - 1 : i;
                byte[] record = new byte[lrecl];
                java.util.Arrays.fill(record, (byte) ' ');
                System.arraycopy(data, start, record, 0, Math.min(lrecl, end - start));
                records.add(record);
                start = i + 1;
            }
        }
        return records;
    }

    private static void deleteTree(Path root) {
        try (var paths = Files.walk(root)) {
            paths.sorted(java.util.Comparator.reverseOrder()).forEach(path -> path.toFile().delete());
        } catch (IOException ignored) {
            // a temporary directory: nothing depends on its removal
        }
    }

    private Path dataDir() {
        return copybookDir.toAbsolutePath().normalize().resolveSibling("data");
    }

    /** Opens a load: one connection and transaction per schema, committed together by {@link Load#commit()}. */
    public Load begin() {
        return new Load();
    }

    /** One REPRO run across schemas; closing it without {@link #commit()} rolls everything back. */
    @NoCobolSource(reason = "bulk load transaction")
    public final class Load implements AutoCloseable {
        private final Map<String, Connection> open = new LinkedHashMap<>();
        private boolean committed;

        /** REPRO {@code records} (ASCII) into {@code table}; duplicates are kept out and returned. */
        public TableAppender.Result append(Dataset.Table table, List<byte[]> records) {
            TableAppender appender = new TableAppender(dataset(table), copybookDir);
            try {
                Connection connection = open.get(appender.schema());
                if (connection == null) {
                    connection = TableAppender.connect(jdbcUrl, appender.schema(), environment::getProperty,
                            secretsDir);
                    connection.setAutoCommit(false);
                    open.put(appender.schema(), connection);
                }
                return appender.append(connection, records);
            } catch (SQLException e) {
                throw new LoadException(table.qualified() + ": " + e.getMessage(), e, false);
            }
        }

        public void commit() {
            for (Map.Entry<String, Connection> entry : open.entrySet()) {
                try {
                    entry.getValue().commit();
                } catch (SQLException e) {
                    throw new LoadException("commit of schema " + entry.getKey() + " failed: " + e.getMessage(), e,
                            true);
                }
            }
            committed = true;
        }

        @Override
        public void close() {
            for (Connection connection : open.values()) {
                try {
                    if (!committed) {
                        connection.rollback();
                    }
                    connection.close();
                } catch (SQLException ignored) {
                    // the outcome is already decided: committed, or rolled back by the closed connection
                }
            }
        }
    }
}
