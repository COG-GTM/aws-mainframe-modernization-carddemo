package com.aws.carddemo.domain;

import jakarta.persistence.Column;
import jakarta.persistence.EmbeddedId;
import jakarta.persistence.Entity;
import jakarta.persistence.Table;
import java.math.BigDecimal;

/** TCATBALF VSAM KSDS - copybook CVTRA01Y (TRAN-CAT-BAL-RECORD, 50 bytes). */
@Entity
@Table(name = "tran_cat_balance")
public class TranCatBalance {

    @EmbeddedId
    private TranCatBalanceId id;

    /** TRAN-CAT-BAL PIC S9(09)V99. */
    @Column(name = "balance", precision = 11, scale = 2)
    private BigDecimal balance = BigDecimal.ZERO.setScale(2);

    public TranCatBalance() {
    }

    public TranCatBalance(TranCatBalanceId id, BigDecimal balance) {
        this.id = id;
        this.balance = balance;
    }

    public TranCatBalanceId getId() { return id; }
    public void setId(TranCatBalanceId id) { this.id = id; }
    public BigDecimal getBalance() { return balance; }
    public void setBalance(BigDecimal balance) { this.balance = balance; }
}
