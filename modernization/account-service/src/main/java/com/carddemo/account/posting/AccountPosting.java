package com.carddemo.account.posting;

import com.carddemo.common.traceability.CobolSource;
import jakarta.persistence.Column;
import jakarta.persistence.Entity;
import jakarta.persistence.Id;
import jakarta.persistence.Table;
import java.math.BigDecimal;

/**
 * One posted daily transaction's account delta in {@code account.account_postings} (V5): the CBTRN02C
 * {@code 2800-UPDATE-ACCOUNT-REC} applied for a TRAN-ID, with the balances it left, so a replay returns them unchanged.
 */
@Entity
@Table(name = "account_postings")
@CobolSource(program = "CBTRN02C", paragraph = "2800-UPDATE-ACCOUNT-REC")
public class AccountPosting {

    @Id
    @Column(name = "tran_id", nullable = false, length = 16)
    private String tranId;

    @Column(name = "acct_id", nullable = false)
    private Long acctId;

    @Column(name = "amt", nullable = false, precision = 11, scale = 2)
    private BigDecimal amt;

    @Column(name = "curr_bal_before", nullable = false, precision = 12, scale = 2)
    private BigDecimal currBalBefore;

    @Column(name = "curr_bal_after", nullable = false, precision = 12, scale = 2)
    private BigDecimal currBalAfter;

    @Column(name = "curr_cyc_credit_after", nullable = false, precision = 12, scale = 2)
    private BigDecimal currCycCreditAfter;

    @Column(name = "curr_cyc_debit_after", nullable = false, precision = 12, scale = 2)
    private BigDecimal currCycDebitAfter;

    protected AccountPosting() {
    }

    public AccountPosting(String tranId, Long acctId, BigDecimal amt, BigDecimal currBalBefore,
                          BigDecimal currBalAfter, BigDecimal currCycCreditAfter, BigDecimal currCycDebitAfter) {
        this.tranId = tranId;
        this.acctId = acctId;
        this.amt = amt;
        this.currBalBefore = currBalBefore;
        this.currBalAfter = currBalAfter;
        this.currCycCreditAfter = currCycCreditAfter;
        this.currCycDebitAfter = currCycDebitAfter;
    }

    public String getTranId() {
        return tranId;
    }

    public Long getAcctId() {
        return acctId;
    }

    public BigDecimal getAmt() {
        return amt;
    }

    public BigDecimal getCurrBalBefore() {
        return currBalBefore;
    }

    public BigDecimal getCurrBalAfter() {
        return currBalAfter;
    }

    public BigDecimal getCurrCycCreditAfter() {
        return currCycCreditAfter;
    }

    public BigDecimal getCurrCycDebitAfter() {
        return currCycDebitAfter;
    }
}
