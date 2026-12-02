package com.carddemo.batch.domain;

import com.carddemo.common.traceability.CobolRecord;
import com.carddemo.common.traceability.CobolSource;
import jakarta.persistence.Column;
import jakarta.persistence.EmbeddedId;
import jakarta.persistence.Entity;
import jakarta.persistence.Table;

/**
 * One DALYREJS record written by CBTRN02C {@code 2500-WRITE-REJECT-REC} in {@code batch.dalytran_rejects}: the
 * original 350 input bytes ({@code REJECT-TRAN-DATA}) plus the validation trailer, keyed like the rejected
 * {@link DalytranInput} row. Column contract in docs/migration/copybook-to-schema.md.
 */
@Entity
@Table(name = "dalytran_rejects")
@CobolRecord(copybook = "CVTRA06Y", record = "DALYTRAN-RECORD")
@CobolSource(program = "CBTRN02C", paragraph = "2500-WRITE-REJECT-REC")
public class DalytranReject {

    @EmbeddedId
    private DalytranRecordId id;

    @Column(name = "reject_tran_data", nullable = false)
    private byte[] rejectTranData;

    @Column(name = "fail_reason", nullable = false)
    private Short failReason;

    @Column(name = "fail_reason_desc", length = 76)
    private String failReasonDesc;

    protected DalytranReject() {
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
