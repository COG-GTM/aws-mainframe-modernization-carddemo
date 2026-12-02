package com.carddemo.batch.posttran;

import com.carddemo.common.traceability.CobolSource;

/** The TRAN-ID is already posted with other content: CBTRN02C's WRITE of a duplicate TRANSACT key fails. */
@CobolSource(program = "CBTRN02C", paragraph = "2900-WRITE-TRANSACTION-FILE")
public class PostingConflictException extends RuntimeException {

    public PostingConflictException(String tranId, String detail) {
        super("TRAN-ID " + tranId + " is already posted with other content: " + detail);
    }
}
