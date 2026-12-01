package com.aws.carddemo;

import com.aws.carddemo.domain.Account;
import com.aws.carddemo.domain.Transaction;
import java.math.BigDecimal;
import java.time.Clock;
import java.time.Instant;
import java.time.ZoneOffset;

/** Synthetic records used by the tests (no data copied from the sample files). */
public final class TestFixtures {

    public static final Clock FIXED_CLOCK = Clock.fixed(Instant.parse("2024-03-15T10:20:30.45Z"), ZoneOffset.UTC);

    private TestFixtures() {
    }

    public static Account account(long id, String balance, String creditLimit, String expiry) {
        Account a = new Account();
        a.setAccountId(id);
        a.setActiveStatus("Y");
        a.setCurrentBalance(new BigDecimal(balance));
        a.setCreditLimit(new BigDecimal(creditLimit));
        a.setCashCreditLimit(new BigDecimal("100.00"));
        a.setOpenDate("2020-01-01");
        a.setExpirationDate(expiry);
        a.setReissueDate("2020-01-01");
        a.setCurrentCycleCredit(new BigDecimal("0.00"));
        a.setCurrentCycleDebit(new BigDecimal("0.00"));
        a.setAddressZip("00000");
        a.setGroupId("");
        return a;
    }

    public static Transaction daily(String id, String card, String amount, String origTs) {
        Transaction t = new Transaction();
        t.setTransactionId(id);
        t.setTypeCode("01");
        t.setCategoryCode(1);
        t.setSource("POS TERM");
        t.setDescription("Test purchase");
        t.setAmount(new BigDecimal(amount));
        t.setMerchantId(1L);
        t.setMerchantName("Test Merchant");
        t.setMerchantCity("Test City");
        t.setMerchantZip("00000");
        t.setCardNumber(card);
        t.setOriginalTimestamp(origTs);
        t.setProcessedTimestamp("");
        return t;
    }
}
