package com.aws.carddemo.domain;

import jakarta.persistence.Column;
import jakarta.persistence.Entity;
import jakarta.persistence.Id;
import jakarta.persistence.Index;
import jakarta.persistence.Table;

/** CCXREF VSAM KSDS (+ CXACAIX on account id) - copybook CVACT03Y (CARD-XREF-RECORD, 50 bytes). */
@Entity
@Table(name = "card_xref", indexes = @Index(name = "idx_xref_acct", columnList = "acct_id"))
public class CardXref {

    /** XREF-CARD-NUM PIC X(16) - record key. */
    @Id
    @Column(name = "card_num", length = 16)
    private String cardNumber;

    /** XREF-CUST-ID PIC 9(09). */
    @Column(name = "cust_id")
    private Long customerId;

    /** XREF-ACCT-ID PIC 9(11) - alternate index CXACAIX. */
    @Column(name = "acct_id")
    private Long accountId;

    public CardXref() {
    }

    public CardXref(String cardNumber, Long customerId, Long accountId) {
        this.cardNumber = cardNumber;
        this.customerId = customerId;
        this.accountId = accountId;
    }

    public String getCardNumber() { return cardNumber; }
    public void setCardNumber(String cardNumber) { this.cardNumber = cardNumber; }
    public Long getCustomerId() { return customerId; }
    public void setCustomerId(Long customerId) { this.customerId = customerId; }
    public Long getAccountId() { return accountId; }
    public void setAccountId(Long accountId) { this.accountId = accountId; }
}
