package com.carddemo.batch.domain;

import com.carddemo.common.cobol.CobolDecimal;
import com.carddemo.common.traceability.CobolField;
import com.carddemo.common.traceability.CobolRecord;
import com.carddemo.common.traceability.CobolSource;
import jakarta.persistence.Column;
import jakarta.persistence.EmbeddedId;
import jakarta.persistence.Entity;
import jakarta.persistence.PostLoad;
import jakarta.persistence.PostPersist;
import jakarta.persistence.Table;
import jakarta.persistence.Transient;
import org.hibernate.annotations.JdbcTypeCode;
import org.hibernate.type.SqlTypes;
import org.springframework.data.domain.Persistable;
import java.math.BigDecimal;

/**
 * One staged POSTTRAN DALYTRAN record (CVTRA06Y DALYTRAN-RECORD) in {@code batch.dalytran_input}; column contract in
 * docs/migration/copybook-to-schema.md. {@code rawRecord} keeps the 350 input bytes for the reject record; numeric
 * columns are null when their bytes are not numeric. Keyed by job instance and file position (L23).
 */
@Entity
@Table(name = "dalytran_input")
@CobolRecord(copybook = "CVTRA06Y", record = "DALYTRAN-RECORD")
@CobolSource(program = "CBTRN02C", paragraph = "1000-DALYTRAN-GET-NEXT")
public class DalytranInput implements Persistable<DalytranRecordId> {

    @EmbeddedId
    private DalytranRecordId id;

    @Column(name = "raw_record", nullable = false)
    private byte[] rawRecord;

    @CobolField("DALYTRAN-ID")
    @Column(name = "dalytran_id", length = 16)
    private String dalytranId;

    @CobolField("DALYTRAN-TYPE-CD")
    @Column(name = "type_cd", length = 2)
    private String typeCd;

    @CobolField("DALYTRAN-CAT-CD")
    @Column(name = "cat_cd")
    private Short catCd;

    @CobolField("DALYTRAN-SOURCE")
    @Column(name = "source", length = 10)
    private String source;

    @CobolField("DALYTRAN-DESC")
    @Column(name = "description", length = 100)
    private String description;

    @CobolField("DALYTRAN-AMT")
    @Column(name = "amt", precision = 11, scale = 2)
    private BigDecimal amt;

    @CobolField("DALYTRAN-MERCHANT-ID")
    @Column(name = "merchant_id")
    private Long merchantId;

    @CobolField("DALYTRAN-MERCHANT-NAME")
    @Column(name = "merchant_name", length = 50)
    private String merchantName;

    @CobolField("DALYTRAN-MERCHANT-CITY")
    @Column(name = "merchant_city", length = 50)
    private String merchantCity;

    @CobolField("DALYTRAN-MERCHANT-ZIP")
    @Column(name = "merchant_zip", length = 10)
    private String merchantZip;

    @CobolField("DALYTRAN-CARD-NUM")
    @Column(name = "card_num", length = 16)
    private String cardNum;

    @CobolField("DALYTRAN-ORIG-TS")
    @JdbcTypeCode(SqlTypes.CHAR)
    @Column(name = "orig_ts", nullable = false, length = 26)
    private String origTs;

    @CobolField("DALYTRAN-PROC-TS")
    @JdbcTypeCode(SqlTypes.CHAR)
    @Column(name = "proc_ts", nullable = false, length = 26)
    private String procTs;

    /** No version column: a WRITE of an existing key must fail (DUPREC), so new instances persist, never merge. */
    @Transient
    private boolean isNew = true;

    protected DalytranInput() {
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

    public DalytranInput(DalytranRecordId id) {
        this.id = id;
    }

    public DalytranRecordId getId() {
        return id;
    }

    public byte[] getRawRecord() {
        return rawRecord;
    }

    public void setRawRecord(byte[] rawRecord) {
        this.rawRecord = rawRecord;
    }

    public String getDalytranId() {
        return dalytranId;
    }

    public void setDalytranId(String dalytranId) {
        this.dalytranId = dalytranId;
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
}
