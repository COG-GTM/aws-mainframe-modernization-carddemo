package com.aws.carddemo.domain;

import jakarta.persistence.Column;
import jakarta.persistence.Entity;
import jakarta.persistence.Id;
import jakarta.persistence.Table;

/** CUSTDAT VSAM KSDS - copybook CVCUS01Y (CUSTOMER-RECORD, 500 bytes). */
@Entity
@Table(name = "customer")
public class Customer {

    /** CUST-ID PIC 9(09) - record key. */
    @Id
    @Column(name = "cust_id")
    private Long customerId;

    @Column(name = "first_name", length = 25)
    private String firstName;
    @Column(name = "middle_name", length = 25)
    private String middleName;
    @Column(name = "last_name", length = 25)
    private String lastName;
    @Column(name = "addr_line_1", length = 50)
    private String addressLine1;
    @Column(name = "addr_line_2", length = 50)
    private String addressLine2;
    /** CUST-ADDR-LINE-3 - used as the city on the account update screen. */
    @Column(name = "addr_line_3", length = 50)
    private String addressLine3;
    @Column(name = "addr_state_cd", length = 2)
    private String stateCode;
    @Column(name = "addr_country_cd", length = 3)
    private String countryCode;
    @Column(name = "addr_zip", length = 10)
    private String zip;
    @Column(name = "phone_num_1", length = 15)
    private String phoneNumber1;
    @Column(name = "phone_num_2", length = 15)
    private String phoneNumber2;
    /** CUST-SSN PIC 9(09). */
    @Column(name = "ssn")
    private Long ssn;
    @Column(name = "govt_issued_id", length = 20)
    private String governmentIssuedId;
    /** CUST-DOB-YYYY-MM-DD PIC X(10). */
    @Column(name = "dob", length = 10)
    private String dateOfBirth;
    @Column(name = "eft_account_id", length = 10)
    private String eftAccountId;
    @Column(name = "pri_card_holder_ind", length = 1)
    private String primaryCardHolderIndicator;
    /** CUST-FICO-CREDIT-SCORE PIC 9(03). */
    @Column(name = "fico_credit_score")
    private Integer ficoCreditScore;

    public Long getCustomerId() { return customerId; }
    public void setCustomerId(Long customerId) { this.customerId = customerId; }
    public String getFirstName() { return firstName; }
    public void setFirstName(String firstName) { this.firstName = firstName; }
    public String getMiddleName() { return middleName; }
    public void setMiddleName(String middleName) { this.middleName = middleName; }
    public String getLastName() { return lastName; }
    public void setLastName(String lastName) { this.lastName = lastName; }
    public String getAddressLine1() { return addressLine1; }
    public void setAddressLine1(String addressLine1) { this.addressLine1 = addressLine1; }
    public String getAddressLine2() { return addressLine2; }
    public void setAddressLine2(String addressLine2) { this.addressLine2 = addressLine2; }
    public String getAddressLine3() { return addressLine3; }
    public void setAddressLine3(String addressLine3) { this.addressLine3 = addressLine3; }
    public String getStateCode() { return stateCode; }
    public void setStateCode(String stateCode) { this.stateCode = stateCode; }
    public String getCountryCode() { return countryCode; }
    public void setCountryCode(String countryCode) { this.countryCode = countryCode; }
    public String getZip() { return zip; }
    public void setZip(String zip) { this.zip = zip; }
    public String getPhoneNumber1() { return phoneNumber1; }
    public void setPhoneNumber1(String phoneNumber1) { this.phoneNumber1 = phoneNumber1; }
    public String getPhoneNumber2() { return phoneNumber2; }
    public void setPhoneNumber2(String phoneNumber2) { this.phoneNumber2 = phoneNumber2; }
    public Long getSsn() { return ssn; }
    public void setSsn(Long ssn) { this.ssn = ssn; }
    public String getGovernmentIssuedId() { return governmentIssuedId; }
    public void setGovernmentIssuedId(String governmentIssuedId) { this.governmentIssuedId = governmentIssuedId; }
    public String getDateOfBirth() { return dateOfBirth; }
    public void setDateOfBirth(String dateOfBirth) { this.dateOfBirth = dateOfBirth; }
    public String getEftAccountId() { return eftAccountId; }
    public void setEftAccountId(String eftAccountId) { this.eftAccountId = eftAccountId; }
    public String getPrimaryCardHolderIndicator() { return primaryCardHolderIndicator; }
    public void setPrimaryCardHolderIndicator(String v) { this.primaryCardHolderIndicator = v; }
    public Integer getFicoCreditScore() { return ficoCreditScore; }
    public void setFicoCreditScore(Integer ficoCreditScore) { this.ficoCreditScore = ficoCreditScore; }
}
