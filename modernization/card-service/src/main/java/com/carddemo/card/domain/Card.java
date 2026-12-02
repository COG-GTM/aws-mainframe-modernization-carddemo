package com.carddemo.card.domain;

import com.carddemo.common.traceability.CobolField;
import com.carddemo.common.traceability.CobolRecord;
import com.carddemo.common.traceability.CobolSource;
import jakarta.persistence.Column;
import jakarta.persistence.Entity;
import jakarta.persistence.Id;
import jakarta.persistence.Table;
import jakarta.persistence.Version;
import org.hibernate.annotations.Generated;
import java.time.LocalDate;

/**
 * CARDDATA KSDS record (CVACT02Y CARD-RECORD) in {@code card.cards}; column contract in
 * docs/migration/copybook-to-schema.md. {@code CARD-CVV-CD} is not stored (d-cvv-storage). {@code insertSeq} orders
 * duplicates on the CARDAIX alternate index (L13); {@code version} is the optimistic lock for COCRDUPC
 * {@code 9300-CHECK-CHANGE-IN-REC} / {@code 9200-WRITE-PROCESSING} (ADR-0006, L18).
 */
@Entity
@Table(name = "cards")
@CobolRecord(copybook = "CVACT02Y", record = "CARD-RECORD")
@CobolSource(program = "COCRDSLC", paragraph = "9100-GETCARD-BYACCTCARD")
@CobolSource(program = "COCRDUPC", paragraph = "9200-WRITE-PROCESSING")
public class Card {

    @CobolField("CARD-NUM")
    @Id
    @Column(name = "card_num", nullable = false, length = 16)
    private String cardNum;

    @CobolField("CARD-ACCT-ID")
    @Column(name = "acct_id", nullable = false)
    private Long acctId;

    @CobolField("CARD-EMBOSSED-NAME")
    @Column(name = "embossed_name", length = 50)
    private String embossedName;

    @CobolField("CARD-EXPIRAION-DATE")
    @Column(name = "expiration_date")
    private LocalDate expirationDate;

    @CobolField("CARD-ACTIVE-STATUS")
    @Column(name = "active_status", length = 1)
    private String activeStatus;

    @Generated
    @Column(name = "insert_seq", insertable = false, updatable = false)
    private Long insertSeq;

    @Version
    @Column(name = "version", nullable = false)
    private Long version;

    protected Card() {
    }

    public Card(String cardNum) {
        this.cardNum = cardNum;
    }

    public String getCardNum() {
        return cardNum;
    }

    public Long getAcctId() {
        return acctId;
    }

    public void setAcctId(Long acctId) {
        this.acctId = acctId;
    }

    public String getEmbossedName() {
        return embossedName;
    }

    public void setEmbossedName(String embossedName) {
        this.embossedName = embossedName;
    }

    public LocalDate getExpirationDate() {
        return expirationDate;
    }

    public void setExpirationDate(LocalDate expirationDate) {
        this.expirationDate = expirationDate;
    }

    public String getActiveStatus() {
        return activeStatus;
    }

    public void setActiveStatus(String activeStatus) {
        this.activeStatus = activeStatus;
    }

    public Long getInsertSeq() {
        return insertSeq;
    }

    public Long getVersion() {
        return version;
    }
}
