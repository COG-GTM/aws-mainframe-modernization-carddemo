package com.carddemo.transaction.domain;

import com.carddemo.common.traceability.CobolSource;
import org.springframework.data.jpa.repository.JpaRepository;

/**
 * DISCGRP by {@code DIS-GROUP-KEY}.
 */
@CobolSource(program = "CBACT04C", paragraph = "1200-GET-INTEREST-RATE")
public interface DisclosureGroupRepository extends JpaRepository<DisclosureGroup, DisclosureGroupId> {
}
