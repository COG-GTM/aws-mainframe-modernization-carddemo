package com.aws.carddemo.domain;

import jakarta.persistence.Column;
import jakarta.persistence.EmbeddedId;
import jakarta.persistence.Entity;
import jakarta.persistence.Table;
import java.math.BigDecimal;

/** DISCGRP VSAM KSDS - copybook CVTRA02Y (DIS-GROUP-RECORD, 50 bytes). */
@Entity
@Table(name = "disclosure_group")
public class DisclosureGroup {

    public static final String DEFAULT_GROUP = "DEFAULT";

    @EmbeddedId
    private DisclosureGroupId id;

    /** DIS-INT-RATE PIC S9(04)V99 - annual percentage rate. */
    @Column(name = "int_rate", precision = 6, scale = 2)
    private BigDecimal interestRate;

    public DisclosureGroup() {
    }

    public DisclosureGroup(DisclosureGroupId id, BigDecimal interestRate) {
        this.id = id;
        this.interestRate = interestRate;
    }

    public DisclosureGroupId getId() { return id; }
    public void setId(DisclosureGroupId id) { this.id = id; }
    public BigDecimal getInterestRate() { return interestRate; }
    public void setInterestRate(BigDecimal interestRate) { this.interestRate = interestRate; }
}
