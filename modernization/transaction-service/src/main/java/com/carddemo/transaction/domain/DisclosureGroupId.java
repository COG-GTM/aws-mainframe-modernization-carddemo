package com.carddemo.transaction.domain;

import com.carddemo.common.traceability.CobolField;
import com.carddemo.common.traceability.CobolSource;
import jakarta.persistence.Column;
import jakarta.persistence.Embeddable;
import java.io.Serializable;
import java.util.Objects;

/**
 * {@code DIS-GROUP-KEY} of CVTRA02Y: account group, type and category, in KSDS key order.
 */
@Embeddable
@CobolSource(program = "CBACT04C", paragraph = "1200-GET-INTEREST-RATE")
public class DisclosureGroupId implements Serializable {

    @CobolField("DIS-ACCT-GROUP-ID")
    @Column(name = "acct_group_id", nullable = false, length = 10)
    private String acctGroupId;

    @CobolField("DIS-TRAN-TYPE-CD")
    @Column(name = "type_cd", nullable = false, length = 2)
    private String typeCd;

    @CobolField("DIS-TRAN-CAT-CD")
    @Column(name = "cat_cd", nullable = false)
    private Short catCd;

    protected DisclosureGroupId() {
    }

    public DisclosureGroupId(String acctGroupId, String typeCd, Short catCd) {
        this.acctGroupId = acctGroupId;
        this.typeCd = typeCd;
        this.catCd = catCd;
    }

    public String getAcctGroupId() {
        return acctGroupId;
    }

    public String getTypeCd() {
        return typeCd;
    }

    public Short getCatCd() {
        return catCd;
    }

    @Override
    public boolean equals(Object o) {
        return o instanceof DisclosureGroupId other && Objects.equals(acctGroupId, other.acctGroupId) && Objects.equals(typeCd, other.typeCd) && Objects.equals(catCd, other.catCd);
    }

    @Override
    public int hashCode() {
        return Objects.hash(acctGroupId, typeCd, catCd);
    }

    @Override
    public String toString() {
        return "DisclosureGroupId[" + acctGroupId + "/" + typeCd + "/" + catCd + "]";
    }
}
