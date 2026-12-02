package com.carddemo.account.interest;

import com.carddemo.common.traceability.CobolSource;
import jakarta.persistence.Column;
import jakarta.persistence.Entity;
import jakarta.persistence.Id;
import jakarta.persistence.IdClass;
import jakarta.persistence.Table;
import jakarta.persistence.Transient;
import java.io.Serializable;
import java.math.BigDecimal;
import java.time.OffsetDateTime;
import org.springframework.data.domain.Persistable;

/**
 * One applied CBACT04C {@code 1050-UPDATE-ACCOUNT} per (account, cycle month): what was added and the balance before
 * and after, so a replay returns the stored result instead of charging twice (architecture.md §5.2, L22).
 */
@Entity
@Table(name = "interest_cycles")
@IdClass(InterestCycle.Key.class)
@CobolSource(program = "CBACT04C", paragraph = "1050-UPDATE-ACCOUNT")
public class InterestCycle implements Persistable<InterestCycle.Key> {

    /** Primary key: account and PARM-DATE {@code yyyyMM}. */
    @CobolSource(program = "CBACT04C", paragraph = "1050-UPDATE-ACCOUNT")
    public record Key(Long acctId, String cycleMonth) implements Serializable {
        public Key() {
            this(null, null);
        }
    }

    @Id
    @Column(name = "acct_id", nullable = false)
    private Long acctId;

    @Id
    @Column(name = "cycle_month", nullable = false, length = 6)
    private String cycleMonth;

    @Column(name = "parm_date", nullable = false, length = 10)
    private String parmDate;

    @Column(name = "total_interest", nullable = false, precision = 11, scale = 2)
    private BigDecimal totalInterest;

    @Column(name = "curr_bal_before", nullable = false, precision = 12, scale = 2)
    private BigDecimal currBalBefore;

    @Column(name = "curr_bal_after", nullable = false, precision = 12, scale = 2)
    private BigDecimal currBalAfter;

    @Column(name = "applied_at", nullable = false)
    private OffsetDateTime appliedAt;

    @Transient
    private boolean isNew;

    protected InterestCycle() {
    }

    InterestCycle(Long acctId, String cycleMonth, String parmDate, BigDecimal totalInterest, BigDecimal currBalBefore,
                  BigDecimal currBalAfter) {
        this.acctId = acctId;
        this.cycleMonth = cycleMonth;
        this.parmDate = parmDate;
        this.totalInterest = totalInterest;
        this.currBalBefore = currBalBefore;
        this.currBalAfter = currBalAfter;
        this.appliedAt = OffsetDateTime.now();
        this.isNew = true;
    }

    @Override
    public Key getId() {
        return new Key(acctId, cycleMonth);
    }

    @Override
    public boolean isNew() {
        return isNew;
    }

    public Long getAcctId() {
        return acctId;
    }

    public String getCycleMonth() {
        return cycleMonth;
    }

    public String getParmDate() {
        return parmDate;
    }

    public BigDecimal getTotalInterest() {
        return totalInterest;
    }

    public BigDecimal getCurrBalBefore() {
        return currBalBefore;
    }

    public BigDecimal getCurrBalAfter() {
        return currBalAfter;
    }
}
