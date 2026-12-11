package com.carddemo.batch.intcalc.file;

import com.carddemo.batch.intcalc.domain.TranCatBalance;
import com.carddemo.batch.intcalc.record.RecordCodecs;
import com.carddemo.batch.intcalc.repository.FileStatusException;
import com.carddemo.batch.intcalc.repository.TranCatBalanceSource;
import java.nio.file.Path;
import java.util.Optional;

/** Streams TCATBALF records; enforces the ascending key order a KSDS read sequentially guarantees. */
public final class FileTranCatBalanceSource implements TranCatBalanceSource {

    private final FixedLengthRecords records;
    private String lastKey = "";

    public FileTranCatBalanceSource(Path path) {
        this.records = FixedLengthRecords.open(path, RecordCodecs.TRAN_CAT_BAL_LENGTH, "TRANSACTION CATEGORY BALANCE FILE");
    }

    @Override
    public Optional<TranCatBalance> next() {
        String record = records.next();
        if (record == null) {
            return Optional.empty();
        }
        String key = record.substring(0, 17);
        if (key.compareTo(lastKey) <= 0) {
            throw new FileStatusException("21", "TCATBALF KEY OUT OF SEQUENCE: " + key);
        }
        lastKey = key;
        return Optional.of(RecordCodecs.parseTranCatBalance(record));
    }

    @Override
    public void close() {
        records.close();
    }
}
