package com.carddemo.batch.utility;

import com.carddemo.common.traceability.CobolSource;
import com.carddemo.dataloader.Dataset;
import java.util.List;

/**
 * IDCAMS on a KSDS of record whose table another service owns (ADR-0004): batch-service never holds those schemas'
 * credentials and writes them only through the owning service's {@code /internal/v1} bulk-load API
 * ({@link OwningServices}).
 */
@CobolSource(program = "COMBTRAN", note = "STEP10 REPRO into TRANSACT; also CBIMPORT's loads and TRANBKP's reset")
public interface SystemOfRecord {

    /** Rows inserted, and the keys not loaded because they were already stored (REPRO: RC 8). */
    @CobolSource(program = "COMBTRAN", note = "STEP10 REPRO: duplicate records")
    record Result(int inserted, List<String> duplicateKeys) {
    }

    /** REPRO {@code records} (ASCII copybook records) into {@code table}; keys already stored are kept. */
    Result load(Dataset.Table table, List<byte[]> records);

    /** TRANBKP STEP05R: the table's rows in key order. */
    List<byte[]> unload(Dataset.Table table);

    /** TRANBKP STEP05: deletes the rows with the keys of {@code records}; idempotent. Returns the rows deleted. */
    int delete(Dataset.Table table, List<byte[]> records);

    /** DISCGRP STEP05/STEP10: DELETE + DEFINE CLUSTER, the table emptied. Returns the rows deleted. */
    @CobolSource(program = "DISCGRP", note = "STEP05 DELETE + STEP10 DEFINE CLUSTER")
    int truncate(Dataset.Table table);
}
