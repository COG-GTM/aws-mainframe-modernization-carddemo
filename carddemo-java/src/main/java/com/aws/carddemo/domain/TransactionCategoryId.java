package com.aws.carddemo.domain;

import jakarta.persistence.Column;
import jakarta.persistence.Embeddable;
import java.io.Serializable;
import java.util.Objects;

/** TRAN-CAT-KEY of CVTRA04Y. */
@Embeddable
public class TransactionCategoryId implements Serializable {

    @Column(name = "type_cd", length = 2)
    private String typeCode;
    @Column(name = "cat_cd")
    private Integer categoryCode;

    public TransactionCategoryId() {
    }

    public TransactionCategoryId(String typeCode, Integer categoryCode) {
        this.typeCode = typeCode;
        this.categoryCode = categoryCode;
    }

    public String getTypeCode() { return typeCode; }
    public Integer getCategoryCode() { return categoryCode; }

    @Override
    public boolean equals(Object o) {
        if (this == o) return true;
        if (!(o instanceof TransactionCategoryId other)) return false;
        return Objects.equals(typeCode, other.typeCode) && Objects.equals(categoryCode, other.categoryCode);
    }

    @Override
    public int hashCode() {
        return Objects.hash(typeCode, categoryCode);
    }
}
