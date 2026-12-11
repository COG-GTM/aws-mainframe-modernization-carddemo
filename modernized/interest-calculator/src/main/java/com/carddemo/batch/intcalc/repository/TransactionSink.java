package com.carddemo.batch.intcalc.repository;

import com.carddemo.batch.intcalc.domain.Transaction;

/** TRANSACT opened OUTPUT, ORGANIZATION SEQUENTIAL. */
public interface TransactionSink extends AutoCloseable {

    void write(Transaction transaction);

    @Override
    void close();
}
