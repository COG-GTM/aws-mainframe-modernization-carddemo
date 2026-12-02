package com.carddemo.batch.framework;

import com.carddemo.common.traceability.NoCobolSource;
import java.util.List;

/**
 * The target of IDCAMS DELETE/DEFINE and REPRO (docs/migration/jcl-mapping.md): a table, a batch work dataset or an
 * owning service's bulk API. DELETE+DEFINE of a cluster is {@link #truncate()}; REPRO into it is {@link #load(List)}.
 */
@NoCobolSource(reason = "VSAM cluster abstraction for IDCAMS steps")
public interface ClusterStore {

    String name();

    void truncate();

    /** Appends records in order; returns how many were loaded. */
    long load(List<byte[]> records);

    /** All records in key (load) order. */
    List<byte[]> unload();
}
