package com.carddemo.transaction.posting;

import com.carddemo.common.traceability.CobolSource;
import jakarta.persistence.Column;
import jakarta.persistence.Entity;
import jakarta.persistence.Id;
import jakarta.persistence.Table;
import java.math.BigDecimal;

/**
 * One posted daily transaction in {@code transaction.posting_outbox} (V4): the idempotency record of
 * {@code POST /internal/v1/postings} and its TransactionPosted outbox event, written with the TCATBALF update and the
 * TRANSACT record in one local transaction.
 */
@Entity
@Table(name = "posting_outbox")
@CobolSource(program = "CBTRN02C", paragraph = "2000-POST-TRANSACTION")
public class PostingOutbox {

    public static final String TRANSACTION_POSTED = "TransactionPosted";

    @Id
    @Column(name = "tran_id", nullable = false, length = 16)
    private String tranId;

    @Column(name = "acct_id", nullable = false)
    private Long acctId;

    @Column(name = "type_cd", nullable = false, length = 2)
    private String typeCd;

    @Column(name = "cat_cd", nullable = false)
    private Short catCd;

    @Column(name = "amt", nullable = false, precision = 11, scale = 2)
    private BigDecimal amt;

    @Column(name = "content_sha256", nullable = false, length = 64)
    private String contentSha256;

    @Column(name = "tcatbal_created", nullable = false)
    private boolean tcatbalCreated;

    @Column(name = "tcatbal_before", nullable = false, precision = 11, scale = 2)
    private BigDecimal tcatbalBefore;

    @Column(name = "tcatbal_after", nullable = false, precision = 11, scale = 2)
    private BigDecimal tcatbalAfter;

    @Column(name = "event_type", nullable = false, length = 40)
    private String eventType;

    @Column(name = "payload", nullable = false)
    private String payload;

    @Column(name = "source_job_instance_id")
    private Long sourceJobInstanceId;

    @Column(name = "source_record_seq")
    private Integer sourceRecordSeq;

    protected PostingOutbox() {
    }

    public PostingOutbox(String tranId, Long acctId, String typeCd, Short catCd, BigDecimal amt, String contentSha256,
                         boolean tcatbalCreated, BigDecimal tcatbalBefore, BigDecimal tcatbalAfter, String payload,
                         Long sourceJobInstanceId, Integer sourceRecordSeq) {
        this.tranId = tranId;
        this.acctId = acctId;
        this.typeCd = typeCd;
        this.catCd = catCd;
        this.amt = amt;
        this.contentSha256 = contentSha256;
        this.tcatbalCreated = tcatbalCreated;
        this.tcatbalBefore = tcatbalBefore;
        this.tcatbalAfter = tcatbalAfter;
        this.eventType = TRANSACTION_POSTED;
        this.payload = payload;
        this.sourceJobInstanceId = sourceJobInstanceId;
        this.sourceRecordSeq = sourceRecordSeq;
    }

    public Long getSourceJobInstanceId() {
        return sourceJobInstanceId;
    }

    public Integer getSourceRecordSeq() {
        return sourceRecordSeq;
    }

    public String getTranId() {
        return tranId;
    }

    public Long getAcctId() {
        return acctId;
    }

    public String getTypeCd() {
        return typeCd;
    }

    public Short getCatCd() {
        return catCd;
    }

    public BigDecimal getAmt() {
        return amt;
    }

    public String getContentSha256() {
        return contentSha256;
    }

    public boolean isTcatbalCreated() {
        return tcatbalCreated;
    }

    public BigDecimal getTcatbalBefore() {
        return tcatbalBefore;
    }

    public BigDecimal getTcatbalAfter() {
        return tcatbalAfter;
    }

    public String getEventType() {
        return eventType;
    }

    public String getPayload() {
        return payload;
    }
}
