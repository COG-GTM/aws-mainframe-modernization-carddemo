package com.carddemo.dataloader;

import com.carddemo.common.traceability.NoCobolSource;

/** A load that must stop (the IDCAMS REPRO step ends with a non-zero condition code). */
@NoCobolSource(reason = "loader error type")
public final class LoadException extends RuntimeException {

    private final boolean committed;

    public LoadException(String message) {
        this(message, null, false);
    }

    public LoadException(String message, Throwable cause, boolean committed) {
        super(message, cause);
        this.committed = committed;
    }

    /** True if some schema had already committed when the load stopped. */
    public boolean committed() {
        return committed;
    }

    public LoadException(String message, Throwable cause) {
        this(message, cause, false);
    }
}
