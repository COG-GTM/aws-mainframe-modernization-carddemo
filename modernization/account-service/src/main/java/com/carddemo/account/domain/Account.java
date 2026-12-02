package com.carddemo.account.domain;

import com.carddemo.common.cobol.CobolDecimal;
import com.carddemo.common.traceability.CobolField;
import com.carddemo.common.traceability.CobolRecord;
import com.carddemo.common.traceability.CobolSource;
import jakarta.persistence.Column;
import jakarta.persistence.Entity;
import jakarta.persistence.Id;
import jakarta.persistence.Table;
import jakarta.persistence.Version;
import java.math.BigDecimal;
import java.time.LocalDate;

/**
 * ACCTDATA KSDS record (CVACT01Y ACCOUNT-RECORD) in {@code account.accounts}; column contract in
 * docs/migration/copybook-to-schema.md. {@code version} is the optimistic lock for COACTUPC
 * {@code 9700-CHECK-CHANGE-IN-REC} / {@code 9600-WRITE-PROCESSING} (ADR-0006, L18). Money is scale 2, sized from the
 * {@code S9(10)V99} pictures (L2).
 */
@Entity
@Table(name = "accounts")
@CobolRecord(copybook = "CVACT01Y", record = "ACCOUNT-RECORD")
@CobolSource(program = "COACTVWC", paragraph = "9300-GETACCTDATA-BYACCT")
@CobolSource(program = "COACTUPC", paragraph = "9600-WRITE-PROCESSING")
@CobolSource(program = "CBTRN02C", paragraph = "2800-UPDATE-ACCOUNT-REC")
@CobolSource(program = "CBACT04C", paragraph = "1050-UPDATE-ACCOUNT")
public class Account {

    @CobolField("ACCT-ID")
    @Id
    @Column(name = "acct_id", nullable = false)
    private Long acctId;

    @CobolField("ACCT-ACTIVE-STATUS")
    @Column(name = "active_status", length = 1)
    private String activeStatus;

    @CobolField("ACCT-CURR-BAL")
    @Column(name = "curr_bal", nullable = false, precision = 12, scale = 2)
    private BigDecimal currBal;

    @CobolField("ACCT-CREDIT-LIMIT")
    @Column(name = "credit_limit", nullable = false, precision = 12, scale = 2)
    private BigDecimal creditLimit;

    @CobolField("ACCT-CASH-CREDIT-LIMIT")
    @Column(name = "cash_credit_limit", nullable = false, precision = 12, scale = 2)
    private BigDecimal cashCreditLimit;

    @CobolField("ACCT-OPEN-DATE")
    @Column(name = "open_date")
    private LocalDate openDate;

    @CobolField("ACCT-EXPIRAION-DATE")
    @Column(name = "expiration_date")
    private LocalDate expirationDate;

    @CobolField("ACCT-REISSUE-DATE")
    @Column(name = "reissue_date")
    private LocalDate reissueDate;

    @CobolField("ACCT-CURR-CYC-CREDIT")
    @Column(name = "curr_cyc_credit", nullable = false, precision = 12, scale = 2)
    private BigDecimal currCycCredit;

    @CobolField("ACCT-CURR-CYC-DEBIT")
    @Column(name = "curr_cyc_debit", nullable = false, precision = 12, scale = 2)
    private BigDecimal currCycDebit;

    @CobolField("ACCT-ADDR-ZIP")
    @Column(name = "addr_zip", length = 10)
    private String addrZip;

    @CobolField("ACCT-GROUP-ID")
    @Column(name = "group_id", length = 10)
    private String groupId;

    @Version
    @Column(name = "version", nullable = false)
    private Long version;

    protected Account() {
    }

    public Account(Long acctId) {
        this.acctId = acctId;
    }

    public Long getAcctId() {
        return acctId;
    }

    public String getActiveStatus() {
        return activeStatus;
    }

    public void setActiveStatus(String activeStatus) {
        this.activeStatus = activeStatus;
    }

    public BigDecimal getCurrBal() {
        return currBal;
    }

    /** Stores like a COBOL MOVE into the picture: decimals truncate, high-order digits drop (L1, L2). */
    public void setCurrBal(BigDecimal currBal) {
        this.currBal = currBal == null ? null : CobolDecimal.move(currBal, 10, 2, true);
    }

    public BigDecimal getCreditLimit() {
        return creditLimit;
    }

    /** Stores like a COBOL MOVE into the picture: decimals truncate, high-order digits drop (L1, L2). */
    public void setCreditLimit(BigDecimal creditLimit) {
        this.creditLimit = creditLimit == null ? null : CobolDecimal.move(creditLimit, 10, 2, true);
    }

    public BigDecimal getCashCreditLimit() {
        return cashCreditLimit;
    }

    /** Stores like a COBOL MOVE into the picture: decimals truncate, high-order digits drop (L1, L2). */
    public void setCashCreditLimit(BigDecimal cashCreditLimit) {
        this.cashCreditLimit = cashCreditLimit == null ? null : CobolDecimal.move(cashCreditLimit, 10, 2, true);
    }

    public LocalDate getOpenDate() {
        return openDate;
    }

    public void setOpenDate(LocalDate openDate) {
        this.openDate = openDate;
    }

    public LocalDate getExpirationDate() {
        return expirationDate;
    }

    public void setExpirationDate(LocalDate expirationDate) {
        this.expirationDate = expirationDate;
    }

    public LocalDate getReissueDate() {
        return reissueDate;
    }

    public void setReissueDate(LocalDate reissueDate) {
        this.reissueDate = reissueDate;
    }

    public BigDecimal getCurrCycCredit() {
        return currCycCredit;
    }

    /** Stores like a COBOL MOVE into the picture: decimals truncate, high-order digits drop (L1, L2). */
    public void setCurrCycCredit(BigDecimal currCycCredit) {
        this.currCycCredit = currCycCredit == null ? null : CobolDecimal.move(currCycCredit, 10, 2, true);
    }

    public BigDecimal getCurrCycDebit() {
        return currCycDebit;
    }

    /** Stores like a COBOL MOVE into the picture: decimals truncate, high-order digits drop (L1, L2). */
    public void setCurrCycDebit(BigDecimal currCycDebit) {
        this.currCycDebit = currCycDebit == null ? null : CobolDecimal.move(currCycDebit, 10, 2, true);
    }

    public String getAddrZip() {
        return addrZip;
    }

    public void setAddrZip(String addrZip) {
        this.addrZip = addrZip;
    }

    public String getGroupId() {
        return groupId;
    }

    public void setGroupId(String groupId) {
        this.groupId = groupId;
    }

    public Long getVersion() {
        return version;
    }
}
