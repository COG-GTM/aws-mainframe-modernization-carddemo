package com.aws.carddemo.domain;

import com.fasterxml.jackson.annotation.JsonIgnore;
import jakarta.persistence.Column;
import jakarta.persistence.Entity;
import jakarta.persistence.Id;
import jakarta.persistence.Index;
import jakarta.persistence.PostLoad;
import jakarta.persistence.PostPersist;
import jakarta.persistence.Table;
import jakarta.persistence.Transient;
import java.math.BigDecimal;
import org.springframework.data.domain.Persistable;

/** TRANSACT VSAM KSDS - copybook CVTRA05Y (TRAN-RECORD, 350 bytes). Also models DALYTRAN (CVTRA06Y). */
@Entity
@Table(name = "transactions", indexes = {
        @Index(name = "idx_tran_card", columnList = "card_num"),
        @Index(name = "idx_tran_proc_ts", columnList = "proc_ts")})
public class Transaction implements Persistable<String> {

    /** New records are always INSERTed (VSAM WRITE): a duplicate TRAN-ID fails instead of overwriting. */
    @Transient
    private boolean newRecord = true;


    /** TRAN-ID PIC X(16) - record key. */
    @Id
    @Column(name = "tran_id", length = 16)
    private String transactionId;

    /** TRAN-TYPE-CD PIC X(02). */
    @Column(name = "type_cd", length = 2)
    private String typeCode;

    /** TRAN-CAT-CD PIC 9(04). */
    @Column(name = "cat_cd")
    private Integer categoryCode;

    @Column(name = "source", length = 10)
    private String source;

    @Column(name = "description", length = 100)
    private String description;

    /** TRAN-AMT PIC S9(09)V99. */
    @Column(name = "amount", precision = 11, scale = 2)
    private BigDecimal amount;

    /** TRAN-MERCHANT-ID PIC 9(09). */
    @Column(name = "merchant_id")
    private Long merchantId;

    @Column(name = "merchant_name", length = 50)
    private String merchantName;

    @Column(name = "merchant_city", length = 50)
    private String merchantCity;

    @Column(name = "merchant_zip", length = 10)
    private String merchantZip;

    @Column(name = "card_num", length = 16)
    private String cardNumber;

    /** TRAN-ORIG-TS PIC X(26). */
    @Column(name = "orig_ts", length = 26)
    private String originalTimestamp;

    /** TRAN-PROC-TS PIC X(26). */
    @Column(name = "proc_ts", length = 26)
    private String processedTimestamp;

    public Transaction copy() {
        Transaction t = new Transaction();
        t.transactionId = transactionId;
        t.typeCode = typeCode;
        t.categoryCode = categoryCode;
        t.source = source;
        t.description = description;
        t.amount = amount;
        t.merchantId = merchantId;
        t.merchantName = merchantName;
        t.merchantCity = merchantCity;
        t.merchantZip = merchantZip;
        t.cardNumber = cardNumber;
        t.originalTimestamp = originalTimestamp;
        t.processedTimestamp = processedTimestamp;
        return t;
    }

    public String getTransactionId() { return transactionId; }
    public void setTransactionId(String transactionId) { this.transactionId = transactionId; }
    public String getTypeCode() { return typeCode; }
    public void setTypeCode(String typeCode) { this.typeCode = typeCode; }
    public Integer getCategoryCode() { return categoryCode; }
    public void setCategoryCode(Integer categoryCode) { this.categoryCode = categoryCode; }
    public String getSource() { return source; }
    public void setSource(String source) { this.source = source; }
    public String getDescription() { return description; }
    public void setDescription(String description) { this.description = description; }
    public BigDecimal getAmount() { return amount; }
    public void setAmount(BigDecimal amount) { this.amount = amount; }
    public Long getMerchantId() { return merchantId; }
    public void setMerchantId(Long merchantId) { this.merchantId = merchantId; }
    public String getMerchantName() { return merchantName; }
    public void setMerchantName(String merchantName) { this.merchantName = merchantName; }
    public String getMerchantCity() { return merchantCity; }
    public void setMerchantCity(String merchantCity) { this.merchantCity = merchantCity; }
    public String getMerchantZip() { return merchantZip; }
    public void setMerchantZip(String merchantZip) { this.merchantZip = merchantZip; }
    public String getCardNumber() { return cardNumber; }
    public void setCardNumber(String cardNumber) { this.cardNumber = cardNumber; }
    public String getOriginalTimestamp() { return originalTimestamp; }
    public void setOriginalTimestamp(String originalTimestamp) { this.originalTimestamp = originalTimestamp; }
    public String getProcessedTimestamp() { return processedTimestamp; }
    public void setProcessedTimestamp(String processedTimestamp) { this.processedTimestamp = processedTimestamp; }

    @Override
    @JsonIgnore
    public String getId() {
        return transactionId;
    }

    @Override
    @JsonIgnore
    public boolean isNew() {
        return newRecord;
    }

    @PostLoad
    @PostPersist
    void markNotNew() {
        newRecord = false;
    }
}
