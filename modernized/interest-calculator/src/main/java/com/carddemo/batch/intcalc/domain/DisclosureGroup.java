package com.carddemo.batch.intcalc.domain;

import java.math.BigDecimal;

/** DIS-GROUP-RECORD (copybook CVTRA02Y, RECLN 50). {@code intRate} is DIS-INT-RATE, PIC S9(04)V99 (annual %). */
public record DisclosureGroup(DisclosureGroupKey key, BigDecimal intRate) {
}
