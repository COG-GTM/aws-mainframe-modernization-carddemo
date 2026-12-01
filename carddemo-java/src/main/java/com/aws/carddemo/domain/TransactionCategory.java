package com.aws.carddemo.domain;

import jakarta.persistence.Column;
import jakarta.persistence.EmbeddedId;
import jakarta.persistence.Entity;
import jakarta.persistence.Table;

/** TRANCATG VSAM KSDS - copybook CVTRA04Y (TRAN-CAT-RECORD, 60 bytes). */
@Entity
@Table(name = "transaction_category")
public class TransactionCategory {

    @EmbeddedId
    private TransactionCategoryId id;

    @Column(name = "description", length = 50)
    private String description;

    public TransactionCategory() {
    }

    public TransactionCategory(TransactionCategoryId id, String description) {
        this.id = id;
        this.description = description;
    }

    public TransactionCategoryId getId() { return id; }
    public String getDescription() { return description; }
}
