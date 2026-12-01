package com.aws.carddemo.domain;

import jakarta.persistence.Column;
import jakarta.persistence.Entity;
import jakarta.persistence.Id;
import jakarta.persistence.Index;
import jakarta.persistence.Table;

/** CARDDAT VSAM KSDS (+ CARDAIX on account id) - copybook CVACT02Y (CARD-RECORD, 150 bytes). */
@Entity
@Table(name = "card", indexes = @Index(name = "idx_card_acct", columnList = "acct_id"))
public class Card {

    /** CARD-NUM PIC X(16) - record key. */
    @Id
    @Column(name = "card_num", length = 16)
    private String cardNumber;

    /** CARD-ACCT-ID PIC 9(11) - alternate index CARDAIX. */
    @Column(name = "acct_id")
    private Long accountId;

    /** CARD-CVV-CD PIC 9(03). */
    @Column(name = "cvv_cd")
    private Integer cvvCode;

    /** CARD-EMBOSSED-NAME PIC X(50). */
    @Column(name = "embossed_name", length = 50)
    private String embossedName;

    /** CARD-EXPIRAION-DATE PIC X(10) YYYY-MM-DD. */
    @Column(name = "expiration_date", length = 10)
    private String expirationDate;

    /** CARD-ACTIVE-STATUS PIC X(01). */
    @Column(name = "active_status", length = 1)
    private String activeStatus;

    public String getCardNumber() { return cardNumber; }
    public void setCardNumber(String cardNumber) { this.cardNumber = cardNumber; }
    public Long getAccountId() { return accountId; }
    public void setAccountId(Long accountId) { this.accountId = accountId; }
    public Integer getCvvCode() { return cvvCode; }
    public void setCvvCode(Integer cvvCode) { this.cvvCode = cvvCode; }
    public String getEmbossedName() { return embossedName; }
    public void setEmbossedName(String embossedName) { this.embossedName = embossedName; }
    public String getExpirationDate() { return expirationDate; }
    public void setExpirationDate(String expirationDate) { this.expirationDate = expirationDate; }
    public String getActiveStatus() { return activeStatus; }
    public void setActiveStatus(String activeStatus) { this.activeStatus = activeStatus; }
}
