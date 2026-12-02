package com.carddemo.transaction.domain;

import com.carddemo.common.traceability.CobolField;
import com.carddemo.common.traceability.CobolSource;
import jakarta.persistence.Column;
import jakarta.persistence.Embeddable;
import java.io.Serializable;
import java.util.Objects;

/**
 * {@code TRAN-CAT-KEY} of CVTRA04Y: type and category, in KSDS key order.
 */
@Embeddable
@CobolSource(program = "CBTRN03C", paragraph = "1500-C-LOOKUP-TRANCATG")
public class TranCategoryId implements Serializable {

    @CobolField("TRAN-TYPE-CD")
    @Column(name = "type_cd", nullable = false, length = 2)
    private String typeCd;

    @CobolField("TRAN-CAT-CD")
    @Column(name = "cat_cd", nullable = false)
    private Short catCd;

    protected TranCategoryId() {
    }

    public TranCategoryId(String typeCd, Short catCd) {
        this.typeCd = typeCd;
        this.catCd = catCd;
    }

    public String getTypeCd() {
        return typeCd;
    }

    public Short getCatCd() {
        return catCd;
    }

    @Override
    public boolean equals(Object o) {
        return o instanceof TranCategoryId other && Objects.equals(typeCd, other.typeCd) && Objects.equals(catCd, other.catCd);
    }

    @Override
    public int hashCode() {
        return Objects.hash(typeCd, catCd);
    }

    @Override
    public String toString() {
        return "TranCategoryId[" + typeCd + "/" + catCd + "]";
    }
}
