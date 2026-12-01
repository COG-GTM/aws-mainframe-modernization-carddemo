package com.aws.carddemo.seed;

import com.aws.carddemo.domain.Account;
import com.aws.carddemo.domain.Card;
import com.aws.carddemo.domain.CardXref;
import com.aws.carddemo.domain.Customer;
import com.aws.carddemo.domain.DisclosureGroup;
import com.aws.carddemo.domain.DisclosureGroupId;
import com.aws.carddemo.domain.TranCatBalance;
import com.aws.carddemo.domain.TranCatBalanceId;
import com.aws.carddemo.domain.Transaction;
import com.aws.carddemo.domain.TransactionCategory;
import com.aws.carddemo.domain.TransactionCategoryId;
import com.aws.carddemo.domain.TransactionType;
import com.aws.carddemo.domain.UserSecurity;
import com.aws.carddemo.util.FixedWidthRecord;

/** Record-layout parsers, one per copybook. Field widths mirror the PIC clauses exactly. */
public final class CopybookParsers {

    public static final int USRSEC_LEN = 80;
    public static final int ACCOUNT_LEN = 300;
    public static final int CARD_LEN = 150;
    public static final int XREF_LEN = 50;
    public static final int CUSTOMER_LEN = 500;
    public static final int TRAN_LEN = 350;
    public static final int TCATBAL_LEN = 50;
    public static final int DISCGRP_LEN = 50;
    public static final int TRANTYPE_LEN = 60;
    public static final int TRANCATG_LEN = 60;

    private CopybookParsers() {
    }

    /** CSUSR01Y. The legacy password is skipped; callers assign a new credential. */
    public static UserSecurity user(String data) {
        FixedWidthRecord r = new FixedWidthRecord(data, USRSEC_LEN);
        String id = r.text(8);
        String first = r.text(20);
        String last = r.text(20);
        r.skip(8);
        String type = r.text(1);
        return new UserSecurity(id, first, last, null, type);
    }

    /** CVACT01Y. */
    public static Account account(String data) {
        FixedWidthRecord r = new FixedWidthRecord(data, ACCOUNT_LEN);
        Account a = new Account();
        a.setAccountId(r.number(11));
        a.setActiveStatus(r.text(1));
        a.setCurrentBalance(r.decimal(10, 2));
        a.setCreditLimit(r.decimal(10, 2));
        a.setCashCreditLimit(r.decimal(10, 2));
        a.setOpenDate(r.text(10));
        a.setExpirationDate(r.text(10));
        a.setReissueDate(r.text(10));
        a.setCurrentCycleCredit(r.decimal(10, 2));
        a.setCurrentCycleDebit(r.decimal(10, 2));
        a.setAddressZip(r.text(10));
        a.setGroupId(r.text(10));
        return a;
    }

    /** CVACT02Y. */
    public static Card card(String data) {
        FixedWidthRecord r = new FixedWidthRecord(data, CARD_LEN);
        Card c = new Card();
        c.setCardNumber(r.text(16));
        c.setAccountId(r.number(11));
        c.setCvvCode((int) r.number(3));
        c.setEmbossedName(r.text(50));
        c.setExpirationDate(r.text(10));
        c.setActiveStatus(r.text(1));
        return c;
    }

    /** CVACT03Y. */
    public static CardXref xref(String data) {
        FixedWidthRecord r = new FixedWidthRecord(data, XREF_LEN);
        return new CardXref(r.text(16), r.number(9), r.number(11));
    }

    /** CVCUS01Y. */
    public static Customer customer(String data) {
        FixedWidthRecord r = new FixedWidthRecord(data, CUSTOMER_LEN);
        Customer c = new Customer();
        c.setCustomerId(r.number(9));
        c.setFirstName(r.text(25));
        c.setMiddleName(r.text(25));
        c.setLastName(r.text(25));
        c.setAddressLine1(r.text(50));
        c.setAddressLine2(r.text(50));
        c.setAddressLine3(r.text(50));
        c.setStateCode(r.text(2));
        c.setCountryCode(r.text(3));
        c.setZip(r.text(10));
        c.setPhoneNumber1(r.text(15));
        c.setPhoneNumber2(r.text(15));
        c.setSsn(r.number(9));
        c.setGovernmentIssuedId(r.text(20));
        c.setDateOfBirth(r.text(10));
        c.setEftAccountId(r.text(10));
        c.setPrimaryCardHolderIndicator(r.text(1));
        c.setFicoCreditScore((int) r.number(3));
        return c;
    }

    /** CVTRA05Y (TRAN-RECORD) and CVTRA06Y (DALYTRAN-RECORD) share the same layout. */
    public static Transaction transaction(String data) {
        FixedWidthRecord r = new FixedWidthRecord(data, TRAN_LEN);
        Transaction t = new Transaction();
        t.setTransactionId(r.text(16));
        t.setTypeCode(r.text(2));
        t.setCategoryCode((int) r.number(4));
        t.setSource(r.text(10));
        t.setDescription(r.text(100));
        t.setAmount(r.decimal(9, 2));
        t.setMerchantId(r.number(9));
        t.setMerchantName(r.text(50));
        t.setMerchantCity(r.text(50));
        t.setMerchantZip(r.text(10));
        t.setCardNumber(r.text(16));
        t.setOriginalTimestamp(r.text(26));
        t.setProcessedTimestamp(r.text(26));
        return t;
    }

    /** CVTRA01Y. */
    public static TranCatBalance tranCatBalance(String data) {
        FixedWidthRecord r = new FixedWidthRecord(data, TCATBAL_LEN);
        TranCatBalanceId id = new TranCatBalanceId(r.number(11), r.text(2), (int) r.number(4));
        return new TranCatBalance(id, r.decimal(9, 2));
    }

    /** CVTRA02Y. */
    public static DisclosureGroup disclosureGroup(String data) {
        FixedWidthRecord r = new FixedWidthRecord(data, DISCGRP_LEN);
        DisclosureGroupId id = new DisclosureGroupId(r.text(10), r.text(2), (int) r.number(4));
        return new DisclosureGroup(id, r.decimal(4, 2));
    }

    /** CVTRA03Y. */
    public static TransactionType transactionType(String data) {
        FixedWidthRecord r = new FixedWidthRecord(data, TRANTYPE_LEN);
        return new TransactionType(r.text(2), r.text(50));
    }

    /** CVTRA04Y. */
    public static TransactionCategory transactionCategory(String data) {
        FixedWidthRecord r = new FixedWidthRecord(data, TRANCATG_LEN);
        TransactionCategoryId id = new TransactionCategoryId(r.text(2), (int) r.number(4));
        return new TransactionCategory(id, r.text(50));
    }
}
