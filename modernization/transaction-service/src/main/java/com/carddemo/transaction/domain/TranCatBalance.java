package com.carddemo.transaction.domain;

import com.carddemo.common.cobol.CobolDecimal;
import com.carddemo.common.traceability.CobolField;
import com.carddemo.common.traceability.CobolRecord;
import com.carddemo.common.traceability.CobolSource;
import jakarta.persistence.Column;
import jakarta.persistence.EmbeddedId;
import jakarta.persistence.Entity;
import jakarta.persistence.Table;
import jakarta.persistence.Version;
import java.math.BigDecimal;

/**
 * TCATBALF KSDS record (CVTRA01Y TRAN-CAT-BAL-RECORD) in {@code transaction.tran_cat_balances}; column contract in
 * docs/migration/copybook-to-schema.md. Key {@code TRAN-CAT-KEY} is {@link TranCatBalanceId}. {@code version} is the
 * optimistic lock for the CBTRN02C {@code 2700-B-UPDATE-TCATBAL-REC} rewrite (ADR-0006).
 */
@Entity
@Table(name = "tran_cat_balances")
@CobolRecord(copybook = "CVTRA01Y", record = "TRAN-CAT-BAL-RECORD")
@CobolSource(program = "CBTRN02C", paragraph = "2700-UPDATE-TCATBAL")
@CobolSource(program = "CBACT04C", paragraph = "1000-TCATBALF-GET-NEXT")
public class TranCatBalance {

    @EmbeddedId
    private TranCatBalanceId id;

    @CobolField("TRAN-CAT-BAL")
    @Column(name = "balance", nullable = false, precision = 11, scale = 2)
    private BigDecimal balance;

    @Version
    @Column(name = "version", nullable = false)
    private Long version;

    protected TranCatBalance() {
    }

    public TranCatBalance(TranCatBalanceId id) {
        this.id = id;
    }

    public TranCatBalanceId getId() {
        return id;
    }

    public BigDecimal getBalance() {
        return balance;
    }

    /** Stores like a COBOL MOVE into the picture: decimals truncate, high-order digits drop (L1, L2). */
    public void setBalance(BigDecimal balance) {
        this.balance = balance == null ? null : CobolDecimal.move(balance, 9, 2, true);
    }

    public Long getVersion() {
        return version;
    }
}
