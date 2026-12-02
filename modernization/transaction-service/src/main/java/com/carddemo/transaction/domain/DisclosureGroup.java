package com.carddemo.transaction.domain;

import com.carddemo.common.cobol.CobolDecimal;
import com.carddemo.common.traceability.CobolField;
import com.carddemo.common.traceability.CobolRecord;
import com.carddemo.common.traceability.CobolSource;
import jakarta.persistence.Column;
import jakarta.persistence.EmbeddedId;
import jakarta.persistence.Entity;
import jakarta.persistence.PostLoad;
import jakarta.persistence.PostPersist;
import jakarta.persistence.Table;
import jakarta.persistence.Transient;
import org.springframework.data.domain.Persistable;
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
public class DisclosureGroup implements Persistable<DisclosureGroupId> {

    @EmbeddedId
    private DisclosureGroupId id;

    @CobolField("DIS-INT-RATE")
    @Column(name = "int_rate", nullable = false, precision = 6, scale = 2)
    private BigDecimal intRate;

    /** No version column: a WRITE of an existing key must fail (DUPREC), so new instances persist, never merge. */
    @Transient
    private boolean isNew = true;

    protected DisclosureGroup() {
    }

    @Override
    public boolean isNew() {
        return isNew;
    }

    @PostLoad
    @PostPersist
    void markNotNew() {
        isNew = false;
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

    /** Stores like a COBOL MOVE into the picture: decimals truncate, high-order digits drop (L1, L2). */
    public void setIntRate(BigDecimal intRate) {
        this.intRate = intRate == null ? null : CobolDecimal.move(intRate, 4, 2, true);
    }
}
