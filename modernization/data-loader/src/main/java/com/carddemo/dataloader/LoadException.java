package com.carddemo.dataloader;

import com.carddemo.common.traceability.NoCobolSource;

/** A load that must stop (the IDCAMS REPRO step ends with a non-zero condition code); nothing is committed. */
@NoCobolSource(reason = "loader error type")
public final class LoadException extends RuntimeException {

    public LoadException(String message) {
        super(message);
    }

    public LoadException(String message, Throwable cause) {
        super(message, cause);
    }
}
