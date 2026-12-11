package com.carddemo.batch.intcalc.domain;

/** CARD-XREF-RECORD (copybook CVACT03Y, RECLN 50). Primary key card number, alternate key acct-id. */
public record CardXref(String cardNum, long custId, long acctId) {
}
