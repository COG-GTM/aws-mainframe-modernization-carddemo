package com.carddemo.common.paging;

import com.carddemo.common.cobol.CobolText;
import com.carddemo.common.traceability.CobolSource;

/**
 * STARTBR position plus direction and page size (architecture.md §8). A null or blank start key means "from the top",
 * as COBOL treats a SPACES / LOW-VALUES key (L10).
 */
@CobolSource(program = "COTRN00C", paragraph = "STARTBR-TRANSACT-FILE")
@CobolSource(program = "COUSR00C", paragraph = "STARTBR-USER-SEC-FILE")
public record KeysetPageRequest(String startKey, KeysetDirection direction, int size) {

    public static final int MAX_SIZE = 500;

    public KeysetPageRequest {
        if (size < 1 || size > MAX_SIZE) {
            throw new IllegalArgumentException("size must be between 1 and " + MAX_SIZE);
        }
        startKey = CobolText.trimToNull(startKey) == null ? null : startKey;
        direction = direction == null ? KeysetDirection.FORWARD : direction;
    }

    public boolean fromTop() {
        return startKey == null;
    }

    /** Rows to read in one query: one extra row tells whether the browse can continue in this direction. */
    public int probeSize() {
        return size + 1;
    }
}
