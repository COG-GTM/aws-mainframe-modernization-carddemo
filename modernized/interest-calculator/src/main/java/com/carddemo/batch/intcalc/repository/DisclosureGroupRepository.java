package com.carddemo.batch.intcalc.repository;

import com.carddemo.batch.intcalc.domain.DisclosureGroup;
import com.carddemo.batch.intcalc.domain.DisclosureGroupKey;
import java.util.Optional;

/** DISCGRP opened INPUT, ACCESS RANDOM, keyed by DIS-GROUP-KEY. */
public interface DisclosureGroupRepository extends AutoCloseable {

    /** Empty when the key is not on file (status 23). */
    Optional<DisclosureGroup> findByKey(DisclosureGroupKey key);

    @Override
    void close();
}
