package com.carddemo.batch.intcalc.file;

import com.carddemo.batch.intcalc.domain.CardXref;
import com.carddemo.batch.intcalc.record.RecordCodecs;
import com.carddemo.batch.intcalc.repository.CardXrefRepository;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/** Loads XREFFILE into memory and indexes it by the alternate key (account id). */
public final class FileCardXrefRepository implements CardXrefRepository {

    private final Map<Long, List<CardXref>> byAccount = new HashMap<>();

    public FileCardXrefRepository(Path path) {
        for (String record : FixedLengthRecords.readAll(path, RecordCodecs.CARD_XREF_LENGTH, "CROSS REF FILE")) {
            CardXref xref = RecordCodecs.parseCardXref(record);
            byAccount.computeIfAbsent(xref.acctId(), k -> new ArrayList<>()).add(xref);
        }
        byAccount.values().forEach(list -> list.sort(Comparator.comparing(CardXref::cardNum)));
    }

    @Override
    public List<CardXref> findByAccountId(long acctId) {
        return List.copyOf(byAccount.getOrDefault(acctId, List.of()));
    }

    @Override
    public void close() {
    }
}
