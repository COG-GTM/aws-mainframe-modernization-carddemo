package com.carddemo.transaction.domain;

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
import org.springframework.data.domain.Persistable;

/**
 * TRANTYPE KSDS record (CVTRA03Y TRAN-TYPE-RECORD) in {@code transaction.tran_types}; reference data.
 */
@Entity
@Table(name = "tran_types")
@CobolRecord(copybook = "CVTRA03Y", record = "TRAN-TYPE-RECORD")
@CobolSource(program = "CBTRN03C", paragraph = "1500-B-LOOKUP-TRANTYPE")
public class TranType implements Persistable<String> {

    @CobolField("TRAN-TYPE")
    @Id
    @Column(name = "type_cd", nullable = false, length = 2)
    private String typeCd;

    @CobolField("TRAN-TYPE-DESC")
    @Column(name = "description", length = 50)
    private String description;

    /** No version column: a WRITE of an existing key must fail (DUPREC), so new instances persist, never merge. */
    @Transient
    private boolean isNew = true;

    protected TranType() {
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
        return typeCd;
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
