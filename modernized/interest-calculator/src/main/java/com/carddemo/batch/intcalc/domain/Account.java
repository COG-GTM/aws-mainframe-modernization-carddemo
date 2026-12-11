package com.carddemo.batch.intcalc.domain;

import java.math.BigDecimal;

/**
 * ACCOUNT-RECORD (copybook CVACT01Y, RECLN 300). Mutable because CBACT04C updates the balance
 * fields in place before issuing a REWRITE. {@code filler} carries the trailing 178 bytes so a
 * rewrite does not lose data the program does not own.
 */
public final class Account {

    private final long acctId;
    private final String activeStatus;
    private BigDecimal currBal;
    private final BigDecimal creditLimit;
    private final BigDecimal cashCreditLimit;
    private final String openDate;
    private final String expirationDate;
    private final String reissueDate;
    private BigDecimal currCycCredit;
    private BigDecimal currCycDebit;
    private final String addrZip;
    private final String groupId;
    private final String filler;

    public Account(long acctId, String activeStatus, BigDecimal currBal, BigDecimal creditLimit,
                   BigDecimal cashCreditLimit, String openDate, String expirationDate, String reissueDate,
                   BigDecimal currCycCredit, BigDecimal currCycDebit, String addrZip, String groupId,
                   String filler) {
        this.acctId = acctId;
        this.activeStatus = activeStatus;
        this.currBal = currBal;
        this.creditLimit = creditLimit;
        this.cashCreditLimit = cashCreditLimit;
        this.openDate = openDate;
        this.expirationDate = expirationDate;
        this.reissueDate = reissueDate;
        this.currCycCredit = currCycCredit;
        this.currCycDebit = currCycDebit;
        this.addrZip = addrZip;
        this.groupId = groupId;
        this.filler = filler;
    }

    public Account(Account other) {
        this(other.acctId, other.activeStatus, other.currBal, other.creditLimit, other.cashCreditLimit,
                other.openDate, other.expirationDate, other.reissueDate, other.currCycCredit,
                other.currCycDebit, other.addrZip, other.groupId, other.filler);
    }

    public long getAcctId() { return acctId; }
    public String getActiveStatus() { return activeStatus; }
    public BigDecimal getCurrBal() { return currBal; }
    public BigDecimal getCreditLimit() { return creditLimit; }
    public BigDecimal getCashCreditLimit() { return cashCreditLimit; }
    public String getOpenDate() { return openDate; }
    public String getExpirationDate() { return expirationDate; }
    public String getReissueDate() { return reissueDate; }
    public BigDecimal getCurrCycCredit() { return currCycCredit; }
    public BigDecimal getCurrCycDebit() { return currCycDebit; }
    public String getAddrZip() { return addrZip; }
    public String getGroupId() { return groupId; }
    public String getFiller() { return filler; }

    public void setCurrBal(BigDecimal currBal) { this.currBal = currBal; }
    public void setCurrCycCredit(BigDecimal currCycCredit) { this.currCycCredit = currCycCredit; }
    public void setCurrCycDebit(BigDecimal currCycDebit) { this.currCycDebit = currCycDebit; }
}
