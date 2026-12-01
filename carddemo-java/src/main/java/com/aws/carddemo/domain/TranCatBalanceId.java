package com.aws.carddemo.domain;

import jakarta.persistence.Column;
import jakarta.persistence.Embeddable;
import java.io.Serializable;
import java.util.Objects;

/** TRAN-CAT-KEY of CVTRA01Y. */
@Embeddable
public class TranCatBalanceId implements Serializable {

    @Column(name = "acct_id")
    private Long accountId;
    @Column(name = "type_cd", length = 2)
    private String typeCode;
    @Column(name = "cat_cd")
    private Integer categoryCode;

    public TranCatBalanceId() {
    }

    public TranCatBalanceId(Long accountId, String typeCode, Integer categoryCode) {
        this.accountId = accountId;
        this.typeCode = typeCode;
        this.categoryCode = categoryCode;
    }

    public Long getAccountId() { return accountId; }
    public String getTypeCode() { return typeCode; }
    public Integer getCategoryCode() { return categoryCode; }

    @Override
    public boolean equals(Object o) {
        if (this == o) return true;
        if (!(o instanceof TranCatBalanceId other)) return false;
        return Objects.equals(accountId, other.accountId) && Objects.equals(typeCode, other.typeCode)
                && Objects.equals(categoryCode, other.categoryCode);
    }

    @Override
    public int hashCode() {
        return Objects.hash(accountId, typeCode, categoryCode);
    }
}
