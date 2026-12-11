package com.carddemo.batch.intcalc.domain;

/** DIS-GROUP-KEY (copybook CVTRA02Y). */
public record DisclosureGroupKey(String acctGroupId, String tranTypeCd, int tranCatCd) {

    public static final String DEFAULT_GROUP_ID = "DEFAULT";
}
