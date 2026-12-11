package com.carddemo.batch.intcalc.job;

/** Run statistics: WS-RECORD-COUNT, interest transactions written and account REWRITEs. */
public record JobResult(long recordsRead, long transactionsWritten, long accountsUpdated) {
}
