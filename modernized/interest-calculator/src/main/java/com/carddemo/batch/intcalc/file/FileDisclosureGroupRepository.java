package com.carddemo.batch.intcalc.file;

import com.carddemo.batch.intcalc.domain.DisclosureGroup;
import com.carddemo.batch.intcalc.domain.DisclosureGroupKey;
import com.carddemo.batch.intcalc.record.RecordCodecs;
import com.carddemo.batch.intcalc.repository.DisclosureGroupRepository;
import com.carddemo.batch.intcalc.repository.FileStatusException;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.Map;
import java.util.Optional;

/** Loads DISCGRP into memory keyed by DIS-GROUP-KEY. */
public final class FileDisclosureGroupRepository implements DisclosureGroupRepository {

    private final Map<DisclosureGroupKey, DisclosureGroup> groups = new HashMap<>();

    public FileDisclosureGroupRepository(Path path) {
        for (String record : FixedLengthRecords.readAll(path, RecordCodecs.DIS_GROUP_LENGTH, "DISCLOSURE GROUP FILE")) {
            DisclosureGroup group = RecordCodecs.parseDisclosureGroup(record);
            if (groups.putIfAbsent(group.key(), group) != null) {
                throw new FileStatusException("22", "DUPLICATE DISCLOSURE GROUP KEY: " + group.key());
            }
        }
    }

    @Override
    public Optional<DisclosureGroup> findByKey(DisclosureGroupKey key) {
        return Optional.ofNullable(groups.get(key));
    }

    @Override
    public void close() {
    }
}
