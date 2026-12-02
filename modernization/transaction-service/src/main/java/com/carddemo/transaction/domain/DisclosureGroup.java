package com.carddemo.transaction.domain;

import com.carddemo.common.cobol.CobolDecimal;
import com.carddemo.common.traceability.CobolField;
import com.carddemo.common.traceability.CobolRecord;
import com.carddemo.common.traceability.CobolSource;
import jakarta.persistence.Column;
import jakarta.persistence.EmbeddedId;
import jakarta.persistence.Entity;
import jakarta.persistence.Table;
import java.math.BigDecimal;

/**
 * DISCGRP KSDS record (CVTRA02Y DIS-GROUP-RECORD) in {@code transaction.disclosure_groups}; column contract in
 * docs/migration/copybook-to-schema.md. Read by CBACT04C, which falls back to group {@code DEFAULT}.
 */
@Entity
@Table(name = "disclosure_groups")
@CobolRecord(copybook = "CVTRA02Y", record = "DIS-GROUP-RECORD")
@CobolSource(program = "CBACT04C", paragraph = "1200-GET-INTEREST-RATE")
@CobolSource(program = "CBACT04C", paragraph = "1200-A-GET-DEFAULT-INT-RATE")
public class DisclosureGroup {

    @EmbeddedId
    private DisclosureGroupId id;

    @CobolField("DIS-INT-RATE")
    @Column(name = "int_rate", nullable = false, precision = 6, scale = 2)
    private BigDecimal intRate;

    protected DisclosureGroup() {
    }

    public DisclosureGroup(DisclosureGroupId id) {
        this.id = id;
    }

    public DisclosureGroupId getId() {
        return id;
    }

    public BigDecimal getIntRate() {
        return intRate;
    }

    /** Stores like a COBOL MOVE into the picture: truncated to scale 2, overflow rejected (L1, L2). */
    public void setIntRate(BigDecimal intRate) {
        this.intRate = intRate == null ? null : CobolDecimal.store(intRate, 4, 2);
    }
}
