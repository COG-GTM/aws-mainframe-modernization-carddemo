package com.carddemo.transaction.domain;

import com.carddemo.common.traceability.CobolField;
import com.carddemo.common.traceability.CobolRecord;
import com.carddemo.common.traceability.CobolSource;
import jakarta.persistence.Column;
import jakarta.persistence.Entity;
import jakarta.persistence.Id;
import jakarta.persistence.Table;

/**
 * TRANTYPE KSDS record (CVTRA03Y TRAN-TYPE-RECORD) in {@code transaction.tran_types}; reference data.
 */
@Entity
@Table(name = "tran_types")
@CobolRecord(copybook = "CVTRA03Y", record = "TRAN-TYPE-RECORD")
@CobolSource(program = "CBTRN03C", paragraph = "1500-B-LOOKUP-TRANTYPE")
public class TranType {

    @CobolField("TRAN-TYPE")
    @Id
    @Column(name = "type_cd", nullable = false, length = 2)
    private String typeCd;

    @CobolField("TRAN-TYPE-DESC")
    @Column(name = "description", length = 50)
    private String description;

    protected TranType() {
    }

    public TranType(String typeCd) {
        this.typeCd = typeCd;
    }

    public String getTypeCd() {
        return typeCd;
    }

    public String getDescription() {
        return description;
    }

    public void setDescription(String description) {
        this.description = description;
    }
}
