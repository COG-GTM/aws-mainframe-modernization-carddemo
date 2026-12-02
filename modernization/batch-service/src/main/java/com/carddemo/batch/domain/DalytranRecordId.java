package com.carddemo.batch.domain;

import com.carddemo.common.traceability.CobolSource;
import jakarta.persistence.Column;
import jakarta.persistence.Embeddable;
import java.io.Serializable;
import java.util.Objects;

/**
 * Position of one DALYTRAN record: Spring Batch job instance and 1-based record number in the file (L23).
 */
@Embeddable
@CobolSource(program = "CBTRN02C", paragraph = "2500-WRITE-REJECT-REC")
public class DalytranRecordId implements Serializable {

    @Column(name = "job_instance_id", nullable = false)
    private Long jobInstanceId;

    @Column(name = "record_seq", nullable = false)
    private Integer recordSeq;

    protected DalytranRecordId() {
    }

    public DalytranRecordId(Long jobInstanceId, Integer recordSeq) {
        this.jobInstanceId = jobInstanceId;
        this.recordSeq = recordSeq;
    }

    public Long getJobInstanceId() {
        return jobInstanceId;
    }

    public Integer getRecordSeq() {
        return recordSeq;
    }

    @Override
    public boolean equals(Object o) {
        return o instanceof DalytranRecordId other && Objects.equals(jobInstanceId, other.jobInstanceId) && Objects.equals(recordSeq, other.recordSeq);
    }

    @Override
    public int hashCode() {
        return Objects.hash(jobInstanceId, recordSeq);
    }

    @Override
    public String toString() {
        return "DalytranRecordId[" + jobInstanceId + "/" + recordSeq + "]";
    }
}
