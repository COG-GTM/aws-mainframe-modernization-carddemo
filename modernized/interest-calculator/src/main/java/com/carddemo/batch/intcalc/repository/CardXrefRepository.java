package com.carddemo.batch.intcalc.repository;

import com.carddemo.batch.intcalc.domain.CardXref;
import java.util.List;

/** XREFFILE opened INPUT, ACCESS RANDOM, read through the non-unique alternate key XREF-ACCT-ID. */
public interface CardXrefRepository extends AutoCloseable {

    /** All cross references for the account, in primary key (card number) order; empty if none. */
    List<CardXref> findByAccountId(long acctId);

    @Override
    void close();
}
