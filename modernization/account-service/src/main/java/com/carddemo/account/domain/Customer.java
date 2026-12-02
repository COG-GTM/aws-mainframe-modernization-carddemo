package com.carddemo.account.domain;

import com.carddemo.common.traceability.CobolField;
import com.carddemo.common.traceability.CobolRecord;
import com.carddemo.common.traceability.CobolSource;
import jakarta.persistence.Column;
import jakarta.persistence.Entity;
import jakarta.persistence.Id;
import jakarta.persistence.Table;
import jakarta.persistence.Version;
import java.time.LocalDate;

/**
 * CUSTDATA KSDS record (CVCUS01Y CUSTOMER-RECORD) in {@code account.customers}; column contract in
 * docs/migration/copybook-to-schema.md. Rewritten with the account in one unit of work by COACTUPC
 * {@code 9600-WRITE-PROCESSING}; {@code version} is its optimistic lock (ADR-0006, L18).
 */
@Entity
@Table(name = "customers")
@CobolRecord(copybook = "CVCUS01Y", record = "CUSTOMER-RECORD")
@CobolSource(program = "COACTVWC", paragraph = "9400-GETCUSTDATA-BYCUST")
@CobolSource(program = "COACTUPC", paragraph = "9600-WRITE-PROCESSING")
public class Customer {

    @CobolField("CUST-ID")
    @Id
    @Column(name = "cust_id", nullable = false)
    private Long custId;

    @CobolField("CUST-FIRST-NAME")
    @Column(name = "first_name", length = 25)
    private String firstName;

    @CobolField("CUST-MIDDLE-NAME")
    @Column(name = "middle_name", length = 25)
    private String middleName;

    @CobolField("CUST-LAST-NAME")
    @Column(name = "last_name", length = 25)
    private String lastName;

    @CobolField("CUST-ADDR-LINE-1")
    @Column(name = "addr_line_1", length = 50)
    private String addrLine1;

    @CobolField("CUST-ADDR-LINE-2")
    @Column(name = "addr_line_2", length = 50)
    private String addrLine2;

    @CobolField("CUST-ADDR-LINE-3")
    @Column(name = "addr_line_3", length = 50)
    private String addrLine3;

    @CobolField("CUST-ADDR-STATE-CD")
    @Column(name = "addr_state_cd", length = 2)
    private String addrStateCd;

    @CobolField("CUST-ADDR-COUNTRY-CD")
    @Column(name = "addr_country_cd", length = 3)
    private String addrCountryCd;

    @CobolField("CUST-ADDR-ZIP")
    @Column(name = "addr_zip", length = 10)
    private String addrZip;

    @CobolField("CUST-PHONE-NUM-1")
    @Column(name = "phone_num_1", length = 15)
    private String phoneNum1;

    @CobolField("CUST-PHONE-NUM-2")
    @Column(name = "phone_num_2", length = 15)
    private String phoneNum2;

    @CobolField("CUST-SSN")
    @Column(name = "ssn", nullable = false)
    private Long ssn;

    @CobolField("CUST-GOVT-ISSUED-ID")
    @Column(name = "govt_issued_id", length = 20)
    private String govtIssuedId;

    @CobolField("CUST-DOB-YYYY-MM-DD")
    @Column(name = "dob")
    private LocalDate dob;

    @CobolField("CUST-EFT-ACCOUNT-ID")
    @Column(name = "eft_account_id", length = 10)
    private String eftAccountId;

    @CobolField("CUST-PRI-CARD-HOLDER-IND")
    @Column(name = "pri_card_holder_ind", length = 1)
    private String priCardHolderInd;

    @CobolField("CUST-FICO-CREDIT-SCORE")
    @Column(name = "fico_credit_score", nullable = false)
    private Short ficoCreditScore;

    @Version
    @Column(name = "version", nullable = false)
    private Long version;

    protected Customer() {
    }

    public Customer(Long custId) {
        this.custId = custId;
    }

    public Long getCustId() {
        return custId;
    }

    public String getFirstName() {
        return firstName;
    }

    public void setFirstName(String firstName) {
        this.firstName = firstName;
    }

    public String getMiddleName() {
        return middleName;
    }

    public void setMiddleName(String middleName) {
        this.middleName = middleName;
    }

    public String getLastName() {
        return lastName;
    }

    public void setLastName(String lastName) {
        this.lastName = lastName;
    }

    public String getAddrLine1() {
        return addrLine1;
    }

    public void setAddrLine1(String addrLine1) {
        this.addrLine1 = addrLine1;
    }

    public String getAddrLine2() {
        return addrLine2;
    }

    public void setAddrLine2(String addrLine2) {
        this.addrLine2 = addrLine2;
    }

    public String getAddrLine3() {
        return addrLine3;
    }

    public void setAddrLine3(String addrLine3) {
        this.addrLine3 = addrLine3;
    }

    public String getAddrStateCd() {
        return addrStateCd;
    }

    public void setAddrStateCd(String addrStateCd) {
        this.addrStateCd = addrStateCd;
    }

    public String getAddrCountryCd() {
        return addrCountryCd;
    }

    public void setAddrCountryCd(String addrCountryCd) {
        this.addrCountryCd = addrCountryCd;
    }

    public String getAddrZip() {
        return addrZip;
    }

    public void setAddrZip(String addrZip) {
        this.addrZip = addrZip;
    }

    public String getPhoneNum1() {
        return phoneNum1;
    }

    public void setPhoneNum1(String phoneNum1) {
        this.phoneNum1 = phoneNum1;
    }

    public String getPhoneNum2() {
        return phoneNum2;
    }

    public void setPhoneNum2(String phoneNum2) {
        this.phoneNum2 = phoneNum2;
    }

    public Long getSsn() {
        return ssn;
    }

    public void setSsn(Long ssn) {
        this.ssn = ssn;
    }

    public String getGovtIssuedId() {
        return govtIssuedId;
    }

    public void setGovtIssuedId(String govtIssuedId) {
        this.govtIssuedId = govtIssuedId;
    }

    public LocalDate getDob() {
        return dob;
    }

    public void setDob(LocalDate dob) {
        this.dob = dob;
    }

    public String getEftAccountId() {
        return eftAccountId;
    }

    public void setEftAccountId(String eftAccountId) {
        this.eftAccountId = eftAccountId;
    }

    public String getPriCardHolderInd() {
        return priCardHolderInd;
    }

    public void setPriCardHolderInd(String priCardHolderInd) {
        this.priCardHolderInd = priCardHolderInd;
    }

    public Short getFicoCreditScore() {
        return ficoCreditScore;
    }

    public void setFicoCreditScore(Short ficoCreditScore) {
        this.ficoCreditScore = ficoCreditScore;
    }

    public Long getVersion() {
        return version;
    }
}
