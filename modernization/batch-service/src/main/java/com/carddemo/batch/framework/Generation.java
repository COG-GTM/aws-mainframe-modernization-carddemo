package com.carddemo.batch.framework;

import com.carddemo.common.traceability.CobolSource;
import com.carddemo.common.traceability.NoCobolSource;
import java.nio.file.Path;

/** One generation of a GDG base, e.g. {@code AWS.M2.CARDDEMO.TRANSACT.BKUP.G0003V00}, stored as a file. */
@CobolSource(program = "DEFGDGB")
public record Generation(long id, String base, int number, Path path, RecordFormat format, int lrecl, Status status,
                         long jobInstanceId) {

    /** {@code PENDING}: written by a running or failed step, invisible to {@code (0)}; kept for restart. */
    @NoCobolSource(reason = "Catalog state of a generation")
    public enum Status { PENDING, CATALOGED, ROLLED_OFF }

    /** The absolute generation name. */
    public String dsn() {
        return String.format("%s.G%04dV00", base, number);
    }
}
