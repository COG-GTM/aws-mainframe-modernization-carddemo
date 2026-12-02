package com.carddemo.common.paging;

import com.carddemo.common.traceability.CobolSource;

/** Browse direction: READNEXT (PF8) or READPREV (PF7). */
@CobolSource(program = "COTRN00C", paragraph = "READNEXT-TRANSACT-FILE")
@CobolSource(program = "COTRN00C", paragraph = "READPREV-TRANSACT-FILE")
public enum KeysetDirection {
    FORWARD,
    BACKWARD
}
