package com.carddemo.account.domain;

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
import org.springframework.data.domain.Persistable;

/**
 * CARDXREF KSDS record (CVACT03Y CARD-XREF-RECORD) in {@code account.card_xref}; column contract in
 * docs/migration/copybook-to-schema.md. {@code insertSeq} is assigned by the database on insert and orders duplicates
 * on the CXACAIX alternate index (L13).
 */
@Entity
@Table(name = "card_xref")
@CobolRecord(copybook = "CVACT03Y", record = "CARD-XREF-RECORD")
@CobolSource(program = "COACTVWC", paragraph = "9200-GETCARDXREF-BYACCT")
@CobolSource(program = "COTRN02C", paragraph = "READ-CXACAIX-FILE")
@CobolSource(program = "COTRN02C", paragraph = "READ-CCXREF-FILE")
public class CardXref implements Persistable<String> {

    @CobolField("XREF-CARD-NUM")
    @Id
    @Column(name = "card_num", nullable = false, length = 16)
    private String cardNum;

    @CobolField("XREF-CUST-ID")
    @Column(name = "cust_id", nullable = false)
    private Long custId;

    @CobolField("XREF-ACCT-ID")
    @Column(name = "acct_id", nullable = false)
    private Long acctId;

    @Generated
    @Column(name = "insert_seq", insertable = false, updatable = false)
    private Long insertSeq;

    /** No version column: a WRITE of an existing key must fail (DUPREC), so new instances persist, never merge. */
    @Transient
    private boolean isNew = true;

    protected CardXref() {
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
        return cardNum;
    }

    public CardXref(String cardNum) {
        this.cardNum = cardNum;
    }

    public String getCardNum() {
        return cardNum;
    }

    public Long getCustId() {
        return custId;
    }

    public void setCustId(Long custId) {
        this.custId = custId;
    }

    public Long getAcctId() {
        return acctId;
    }

    public void setAcctId(Long acctId) {
        this.acctId = acctId;
    }

    public Long getInsertSeq() {
        return insertSeq;
    }
}
