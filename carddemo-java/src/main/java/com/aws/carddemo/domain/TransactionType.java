package com.aws.carddemo.domain;

import jakarta.persistence.Column;
import jakarta.persistence.Entity;
import jakarta.persistence.Id;
import jakarta.persistence.Table;

/** TRANTYPE VSAM KSDS - copybook CVTRA03Y (TRAN-TYPE-RECORD, 60 bytes). */
@Entity
@Table(name = "transaction_type")
public class TransactionType {

    @Id
    @Column(name = "type_cd", length = 2)
    private String typeCode;

    @Column(name = "description", length = 50)
    private String description;

    public TransactionType() {
    }

    public TransactionType(String typeCode, String description) {
        this.typeCode = typeCode;
        this.description = description;
    }

    public String getTypeCode() { return typeCode; }
    public String getDescription() { return description; }
}
