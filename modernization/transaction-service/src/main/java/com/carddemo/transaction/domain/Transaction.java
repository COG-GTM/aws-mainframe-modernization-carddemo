package com.carddemo.transaction.domain;

import com.carddemo.common.cobol.CobolDecimal;
import com.carddemo.common.traceability.CobolField;
import com.carddemo.common.traceability.CobolRecord;
import com.carddemo.common.traceability.CobolSource;
import jakarta.persistence.Column;
import jakarta.persistence.Entity;
import jakarta.persistence.Id;
import jakarta.persistence.PostLoad;
import jakarta.persistence.PostPersist;
import jakarta.persistence.Table;
import jakarta.persistence.Transient;
import org.hibernate.annotations.Generated;
import org.hibernate.annotations.JdbcTypeCode;
import org.hibernate.type.SqlTypes;
import org.springframework.data.domain.Persistable;
import java.math.BigDecimal;
import java.time.LocalDateTime;

/**
 * TRANSACT KSDS record (CVTRA05Y TRAN-RECORD) in {@code transaction.transactions}; column contract in
 * docs/migration/copybook-to-schema.md. {@code origTs} / {@code procTs} keep the 26 bytes of {@code TRAN-ORIG-TS} /
 * {@code TRAN-PROC-TS} verbatim (L7, ADR-0012); {@code origAt} / {@code procAt} are parsed copies for display only.
 * {@code insertSeq} orders duplicates on the {@code TRAN-PROC-TS} alternate index (L13).
 */
@Entity
@Table(name = "transactions")
@CobolRecord(copybook = "CVTRA05Y", record = "TRAN-RECORD")
@CobolSource(program = "COTRN01C", paragraph = "READ-TRANSACT-FILE")
@CobolSource(program = "COTRN02C", paragraph = "WRITE-TRANSACT-FILE")
@CobolSource(program = "COBIL00C", paragraph = "WRITE-TRANSACT-FILE")
@CobolSource(program = "CBTRN02C", paragraph = "2900-WRITE-TRANSACTION-FILE")
public class Transaction implements Persistable<String> {

    @CobolField("TRAN-ID")
    @Id
    @Column(name = "tran_id", nullable = false, length = 16)
    private String tranId;

    @CobolField("TRAN-TYPE-CD")
    @Column(name = "type_cd", length = 2)
    private String typeCd;

    @CobolField("TRAN-CAT-CD")
    @Column(name = "cat_cd", nullable = false)
    private Short catCd;

    @CobolField("TRAN-SOURCE")
    @Column(name = "source", length = 10)
    private String source;

    @CobolField("TRAN-DESC")
    @Column(name = "description", length = 100)
    private String description;

    @CobolField("TRAN-AMT")
    @Column(name = "amt", nullable = false, precision = 11, scale = 2)
    private BigDecimal amt;

    @CobolField("TRAN-MERCHANT-ID")
    @Column(name = "merchant_id", nullable = false)
    private Long merchantId;

    @CobolField("TRAN-MERCHANT-NAME")
    @Column(name = "merchant_name", length = 50)
    private String merchantName;

    @CobolField("TRAN-MERCHANT-CITY")
    @Column(name = "merchant_city", length = 50)
    private String merchantCity;

    @CobolField("TRAN-MERCHANT-ZIP")
    @Column(name = "merchant_zip", length = 10)
    private String merchantZip;

    @CobolField("TRAN-CARD-NUM")
    @Column(name = "card_num", length = 16)
    private String cardNum;

    @CobolField("TRAN-ORIG-TS")
    @JdbcTypeCode(SqlTypes.CHAR)
    @Column(name = "orig_ts", nullable = false, length = 26)
    private String origTs;

    @CobolField("TRAN-PROC-TS")
    @JdbcTypeCode(SqlTypes.CHAR)
    @Column(name = "proc_ts", nullable = false, length = 26)
    private String procTs;

    @Column(name = "orig_at")
    private LocalDateTime origAt;

    @Column(name = "proc_at")
    private LocalDateTime procAt;

    @Generated
    @Column(name = "insert_seq", insertable = false, updatable = false)
    private Long insertSeq;

    /** No version column: a WRITE of an existing key must fail (DUPREC), so new instances persist, never merge. */
    @Transient
    private boolean isNew = true;

    protected Transaction() {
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

    @Override
    public String getId() {
        return tranId;
    }

    public Transaction(String tranId) {
        this.tranId = tranId;
    }

    public String getTranId() {
        return tranId;
    }

    public String getTypeCd() {
        return typeCd;
    }

    public void setTypeCd(String typeCd) {
        this.typeCd = typeCd;
    }

    public Short getCatCd() {
        return catCd;
    }

    public void setCatCd(Short catCd) {
        this.catCd = catCd;
    }

    public String getSource() {
        return source;
    }

    public void setSource(String source) {
        this.source = source;
    }

    public String getDescription() {
        return description;
    }

    public void setDescription(String description) {
        this.description = description;
    }

    public BigDecimal getAmt() {
        return amt;
    }

    /** Stores like a COBOL MOVE into the picture: decimals truncate, high-order digits drop (L1, L2). */
    public void setAmt(BigDecimal amt) {
        this.amt = amt == null ? null : CobolDecimal.move(amt, 9, 2, true);
    }

    public Long getMerchantId() {
        return merchantId;
    }

    public void setMerchantId(Long merchantId) {
        this.merchantId = merchantId;
    }

    public String getMerchantName() {
        return merchantName;
    }

    public void setMerchantName(String merchantName) {
        this.merchantName = merchantName;
    }

    public String getMerchantCity() {
        return merchantCity;
    }

    public void setMerchantCity(String merchantCity) {
        this.merchantCity = merchantCity;
    }

    public String getMerchantZip() {
        return merchantZip;
    }

    public void setMerchantZip(String merchantZip) {
        this.merchantZip = merchantZip;
    }

    public String getCardNum() {
        return cardNum;
    }

    public void setCardNum(String cardNum) {
        this.cardNum = cardNum;
    }

    public String getOrigTs() {
        return origTs;
    }

    public void setOrigTs(String origTs) {
        this.origTs = origTs;
    }

    public String getProcTs() {
        return procTs;
    }

    public void setProcTs(String procTs) {
        this.procTs = procTs;
    }

    public LocalDateTime getOrigAt() {
        return origAt;
    }

    public void setOrigAt(LocalDateTime origAt) {
        this.origAt = origAt;
    }

    public LocalDateTime getProcAt() {
        return procAt;
    }

    public void setProcAt(LocalDateTime procAt) {
        this.procAt = procAt;
    }

    public Long getInsertSeq() {
        return insertSeq;
    }
}
