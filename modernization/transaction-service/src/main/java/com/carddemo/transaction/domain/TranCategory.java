package com.carddemo.transaction.domain;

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
import org.springframework.data.domain.Persistable;

/**
 * TRANCATG KSDS record (CVTRA04Y TRAN-CAT-RECORD) in {@code transaction.tran_categories}; reference data.
 */
@Entity
@Table(name = "tran_categories")
@CobolRecord(copybook = "CVTRA04Y", record = "TRAN-CAT-RECORD")
@CobolSource(program = "CBTRN03C", paragraph = "1500-C-LOOKUP-TRANCATG")
public class TranCategory implements Persistable<TranCategoryId> {

    @EmbeddedId
    private TranCategoryId id;

    @CobolField("TRAN-CAT-TYPE-DESC")
    @Column(name = "description", length = 50)
    private String description;

    /** No version column: a WRITE of an existing key must fail (DUPREC), so new instances persist, never merge. */
    @Transient
    private boolean isNew = true;

    protected TranCategory() {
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

    public TranCategory(TranCategoryId id) {
        this.id = id;
    }

    public TranCategoryId getId() {
        return id;
    }

    public String getDescription() {
        return description;
    }

    public void setDescription(String description) {
        this.description = description;
    }
}
