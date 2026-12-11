package com.carddemo.batch.intcalc.repository;

import com.carddemo.batch.intcalc.domain.TranCatBalance;
import java.util.Optional;

/** TCATBALF opened INPUT, ACCESS SEQUENTIAL: records are returned in ascending key order. */
public interface TranCatBalanceSource extends AutoCloseable {

    /** Next record, or empty at end of file (status 10). */
    Optional<TranCatBalance> next();

    @Override
    void close();
}
