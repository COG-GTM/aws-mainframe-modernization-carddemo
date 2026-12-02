package com.carddemo.batch.domain;

import com.carddemo.common.traceability.CobolSource;
import jakarta.persistence.Column;
import jakarta.persistence.EmbeddedId;
import jakarta.persistence.Entity;
import jakarta.persistence.PostLoad;
import jakarta.persistence.PostPersist;
import jakarta.persistence.Table;
import jakarta.persistence.Transient;
import org.springframework.data.domain.Persistable;

/**
 * One DALYREJS record written by CBTRN02C {@code 2500-WRITE-REJECT-REC} in {@code batch.dalytran_rejects}. Its layout
 * is CBTRN02C's own {@code REJECT-RECORD} (no copybook): the original 350 input bytes ({@code REJECT-TRAN-DATA}) plus
 * the validation trailer, keyed like the rejected {@link DalytranInput} row. Column contract in docs/migration/copybook-to-schema.md.
 */
@Entity
@Table(name = "dalytran_rejects")
@CobolSource(program = "CBTRN02C", paragraph = "2500-WRITE-REJECT-REC")
public class DalytranReject implements Persistable<DalytranRecordId> {

    @EmbeddedId
    private DalytranRecordId id;

    @Column(name = "reject_tran_data", nullable = false)
    private byte[] rejectTranData;

    @Column(name = "fail_reason", nullable = false)
    private Short failReason;

    @Column(name = "fail_reason_desc", length = 76)
    private String failReasonDesc;

    /** No version column: a WRITE of an existing key must fail (DUPREC), so new instances persist, never merge. */
    @Transient
    private boolean isNew = true;

    protected DalytranReject() {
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

    public DalytranReject(DalytranRecordId id) {
        this.id = id;
    }

    public DalytranRecordId getId() {
        return id;
    }

    public byte[] getRejectTranData() {
        return rejectTranData;
    }

    public void setRejectTranData(byte[] rejectTranData) {
        this.rejectTranData = rejectTranData;
    }

    public Short getFailReason() {
        return failReason;
    }

    public void setFailReason(Short failReason) {
        this.failReason = failReason;
    }

    public String getFailReasonDesc() {
        return failReasonDesc;
    }

    public void setFailReasonDesc(String failReasonDesc) {
        this.failReasonDesc = failReasonDesc;
    }
}
