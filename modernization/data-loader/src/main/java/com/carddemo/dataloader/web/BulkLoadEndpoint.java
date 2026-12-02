package com.carddemo.dataloader.web;

import com.carddemo.common.security.InternalApi;
import com.carddemo.common.security.ServiceTokens;
import com.carddemo.common.traceability.CobolSource;
import com.carddemo.dataloader.Dataset;
import com.carddemo.dataloader.LoadException;
import com.carddemo.dataloader.OwnedTables;
import com.carddemo.dataloader.TableAppender;
import jakarta.validation.Valid;
import jakarta.validation.constraints.NotNull;
import java.nio.file.Path;
import java.sql.Connection;
import java.sql.SQLException;
import java.util.ArrayList;
import java.util.Base64;
import java.util.List;
import javax.sql.DataSource;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.http.HttpStatus;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.server.ResponseStatusException;

/**
 * The owning service's {@code /internal/v1} bulk-load API for batch-service (ADR-0004, architecture.md §3): batch
 * jobs write a service's tables only through it. Each service exposes it as a {@code @RestController} subclass naming
 * its schema; the database role is the service's own.
 * <ul>
 *   <li>{@code POST /internal/v1/bulk-loads/{table}}: REPRO the records into the table. Idempotent: a key already
 *       stored is kept and returned in {@code duplicateKeys} (the batch job ends RC 8), so a replay changes nothing.
 *   <li>{@code GET /internal/v1/bulk-loads/{table}}: a batch output KSDS (TRANSACT, ACCTDATA, TCATBALF) in key order:
 *       TRANBKP STEP05R's unload, and the nightly cycle's reads of the files earlier jobs rewrote.
 *   <li>{@code POST /internal/v1/bulk-loads/{table}/delete}: TRANBKP STEP05, run once the backup is cataloged: deletes
 *       the rows with the keys of the records sent (the backup). Idempotent; rows stored since the unload stay.
 *   <li>{@code POST /internal/v1/bulk-loads/{table}/truncate}: DISCGRP STEP05/STEP10 (DELETE + DEFINE CLUSTER) of
 *       the disclosure groups before STEP15 REPROs them again.
 * </ul>
 * Records are copybook records in ASCII, each base64 encoded.
 */
@CobolSource(program = "COMBTRAN", note = "STEP10 REPRO into TRANSACT; also CBIMPORT's loads and TRANBKP's reset")
public abstract class BulkLoadEndpoint {

    private static final Logger log = LoggerFactory.getLogger(BulkLoadEndpoint.class);

    /** Request body: the records to load. */
    @CobolSource(program = "COMBTRAN", note = "STEP10 REPRO INFILE(TRANSACT)")
    public record Records(@NotNull List<@NotNull String> records) {
    }

    /** Response body: rows inserted and the keys not loaded because they were already stored. */
    @CobolSource(program = "COMBTRAN", note = "STEP10 REPRO: duplicate records")
    public record Loaded(int inserted, List<String> duplicateKeys) {
    }

    /** Response body: rows deleted. */
    @CobolSource(program = "TRANBKP", note = "STEP05 DELETE CLUSTER")
    public record Deleted(int deleted) {
    }

    private final DataSource dataSource;
    private final String schema;
    private final Path copybookDir;

    protected BulkLoadEndpoint(DataSource dataSource, String schema, String copybookDir) {
        this.dataSource = dataSource;
        this.schema = schema;
        this.copybookDir = TableAppender.checkCopybookDir(Path.of(copybookDir));
    }

    @PostMapping("/internal/v1/bulk-loads/{table}")
    @InternalApi(callers = ServiceTokens.BATCH)
    @CobolSource(program = "COMBTRAN", note = "STEP10 REPRO into TRANSACT; CBIMPORT 4000-FINALIZE")
    public Loaded load(@PathVariable String table, @Valid @RequestBody Records body) {
        Dataset.Table target = owned(table);
        List<byte[]> records = decode(body);
        try (Connection connection = dataSource.getConnection()) {
            connection.setAutoCommit(false);
            try {
                TableAppender.Result result = OwnedTables.load(connection, target, records, copybookDir);
                connection.commit();
                return new Loaded(result.inserted(), result.duplicateKeys());
            } catch (LoadException e) {
                connection.rollback();
                // the conversion message quotes the record key (a card number for cards): neither logged nor answered
                log.warn("bulk load of {} records into {} rejected by the conversion rules", records.size(),
                        target.qualified());
                throw new ResponseStatusException(HttpStatus.UNPROCESSABLE_CONTENT,
                        "a record fails the copybook-to-schema conversion rules; nothing was loaded");
            } catch (SQLException | RuntimeException e) {
                connection.rollback();
                throw e;
            }
        } catch (SQLException e) {
            throw new IllegalStateException("bulk load into " + target.qualified() + " failed", e);
        }
    }

    @GetMapping("/internal/v1/bulk-loads/{table}")
    @InternalApi(callers = ServiceTokens.BATCH)
    @CobolSource(program = "TRANBKP", note = "STEP05R REPRO INFILE(FILEIN): the KSDS in key order")
    public Records unload(@PathVariable String table) {
        Dataset.Table target = OwnedTables.unloadable(schema, table);
        if (target == null) {
            throw new ResponseStatusException(HttpStatus.NOT_FOUND, table + " is not unloaded by a batch job");
        }
        try (Connection connection = dataSource.getConnection()) {
            connection.setReadOnly(true);
            List<byte[]> records = OwnedTables.unload(connection, target, copybookDir);
            return new Records(records.stream().map(Base64.getEncoder()::encodeToString).toList());
        } catch (SQLException e) {
            throw new IllegalStateException("unload of " + target.qualified() + " failed", e);
        }
    }

    @PostMapping("/internal/v1/bulk-loads/{table}/delete")
    @InternalApi(callers = ServiceTokens.BATCH)
    @CobolSource(program = "TRANBKP", note = "STEP05 DELETE CLUSTER: the rows in TRANSACT.BKUP(+1)")
    public Deleted delete(@PathVariable String table, @Valid @RequestBody Records body) {
        Dataset.Table target = resettable(table);
        List<byte[]> records = decode(body);
        try (Connection connection = dataSource.getConnection()) {
            connection.setAutoCommit(false);
            try {
                int deleted = OwnedTables.delete(connection, target, records, copybookDir);
                connection.commit();
                return new Deleted(deleted);
            } catch (SQLException | RuntimeException e) {
                connection.rollback();
                throw e;
            }
        } catch (SQLException e) {
            throw new IllegalStateException("delete from " + target.qualified() + " failed", e);
        }
    }

    @PostMapping("/internal/v1/bulk-loads/{table}/truncate")
    @InternalApi(callers = ServiceTokens.BATCH)
    @CobolSource(program = "DISCGRP", note = "STEP05 DELETE + STEP10 DEFINE AWS.M2.CARDDEMO.DISCGRP.VSAM.KSDS")
    public Deleted truncate(@PathVariable String table) {
        Dataset.Table target = owned(table);
        if (target != com.carddemo.dataloader.Datasets.DISCLOSURE_GROUPS) {
            throw new ResponseStatusException(HttpStatus.NOT_FOUND, table + " is not redefined by a batch job");
        }
        try (Connection connection = dataSource.getConnection()) {
            connection.setAutoCommit(false);
            try {
                int deleted = OwnedTables.truncate(connection, target);
                connection.commit();
                return new Deleted(deleted);
            } catch (SQLException | RuntimeException e) {
                connection.rollback();
                throw e;
            }
        } catch (SQLException e) {
            throw new IllegalStateException("truncate of " + target.qualified() + " failed", e);
        }
    }

    private Dataset.Table resettable(String table) {
        Dataset.Table target = owned(table);
        if (target != com.carddemo.dataloader.Datasets.TRANSACTIONS) {
            throw new ResponseStatusException(HttpStatus.NOT_FOUND, table + " is not reset by a batch job");
        }
        return target;
    }

    private static List<byte[]> decode(Records body) {
        List<byte[]> records = new ArrayList<>(body.records().size());
        for (String record : body.records()) {
            try {
                records.add(Base64.getDecoder().decode(record));
            } catch (IllegalArgumentException e) {
                throw new ResponseStatusException(HttpStatus.BAD_REQUEST, "records must be base64");
            }
        }
        return records;
    }

    private Dataset.Table owned(String table) {
        Dataset.Table target = OwnedTables.table(schema, table);
        if (target == null) {
            throw new ResponseStatusException(HttpStatus.NOT_FOUND, "no bulk load for table " + table);
        }
        return target;
    }
}
