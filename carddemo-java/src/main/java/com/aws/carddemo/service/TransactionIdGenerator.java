package com.aws.carddemo.service;

import com.aws.carddemo.repository.TransactionRepository;
import com.aws.carddemo.util.CobolText;
import org.springframework.stereotype.Component;

/**
 * Online transaction ids: STARTBR TRANSACT at HIGH-VALUES, READPREV, then ADD 1 (COBIL00C/COTRN02C).
 * Callers must run inside the write transaction; concurrent writers are protected by the primary key.
 */
@Component
public class TransactionIdGenerator {

    private final TransactionRepository transactions;

    public TransactionIdGenerator(TransactionRepository transactions) {
        this.transactions = transactions;
    }

    public String next() {
        String max = transactions.findMaxNumericTransactionId();
        long last = max == null || !CobolText.isNumeric(max.trim()) ? 0 : Long.parseLong(max.trim());
        return CobolText.zeroPad(last + 1, 16);
    }
}
