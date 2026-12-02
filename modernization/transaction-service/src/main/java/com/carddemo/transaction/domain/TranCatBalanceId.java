package com.carddemo.transaction.domain;

import com.carddemo.common.traceability.CobolField;
import com.carddemo.common.traceability.CobolSource;
import jakarta.persistence.Column;
import jakarta.persistence.Embeddable;
import java.io.Serializable;
import java.util.Objects;

/**
 * {@code TRAN-CAT-KEY} of CVTRA01Y: account, type and category, in KSDS key order.
 */
@Embeddable
@CobolSource(program = "CBTRN02C", paragraph = "2700-UPDATE-TCATBAL")
public class TranCatBalanceId implements Serializable {

    @CobolField("TRANCAT-ACCT-ID")
    @Column(name = "acct_id", nullable = false)
    private Long acctId;

    @CobolField("TRANCAT-TYPE-CD")
    @Column(name = "type_cd", nullable = false, length = 2)
    private String typeCd;

    @CobolField("TRANCAT-CD")
    @Column(name = "cat_cd", nullable = false)
    private Short catCd;

    protected TranCatBalanceId() {
    }

    public TranCatBalanceId(Long acctId, String typeCd, Short catCd) {
        this.acctId = acctId;
        this.typeCd = typeCd;
        this.catCd = catCd;
    }

    public Long getAcctId() {
        return acctId;
    }

    public String getTypeCd() {
        return typeCd;
    }

    public Short getCatCd() {
        return catCd;
    }

    @Override
    public boolean equals(Object o) {
        return o instanceof TranCatBalanceId other && Objects.equals(acctId, other.acctId) && Objects.equals(typeCd, other.typeCd) && Objects.equals(catCd, other.catCd);
    }

    @Override
    public int hashCode() {
        return Objects.hash(acctId, typeCd, catCd);
    }

    @Override
    public String toString() {
        return "TranCatBalanceId[" + acctId + "/" + typeCd + "/" + catCd + "]";
    }
}
