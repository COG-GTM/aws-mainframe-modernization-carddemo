package com.aws.carddemo.dto;

import com.aws.carddemo.domain.Account;
import com.aws.carddemo.domain.Customer;
import java.math.BigDecimal;

/** COACTVW / COACTUP screen content: ACCOUNT-RECORD joined with CUSTOMER-RECORD via CXACAIX. */
public record AccountDetails(
        Long accountId, String activeStatus, BigDecimal currentBalance, BigDecimal creditLimit,
        BigDecimal cashCreditLimit, String openDate, String expirationDate, String reissueDate,
        BigDecimal currentCycleCredit, BigDecimal currentCycleDebit, String groupId,
        Long customerId, String firstName, String middleName, String lastName,
        String addressLine1, String addressLine2, String city, String stateCode, String countryCode, String zip,
        String phoneNumber1, String phoneNumber2, String ssn, String governmentIssuedId, String dateOfBirth,
        String eftAccountId, String primaryCardHolderIndicator, Integer ficoCreditScore, String message) {

    public static AccountDetails of(Account a, Customer c, String message) {
        return new AccountDetails(a.getAccountId(), a.getActiveStatus(), a.getCurrentBalance(), a.getCreditLimit(),
                a.getCashCreditLimit(), a.getOpenDate(), a.getExpirationDate(), a.getReissueDate(),
                a.getCurrentCycleCredit(), a.getCurrentCycleDebit(), a.getGroupId(),
                c.getCustomerId(), c.getFirstName(), c.getMiddleName(), c.getLastName(),
                c.getAddressLine1(), c.getAddressLine2(), c.getAddressLine3(), c.getStateCode(), c.getCountryCode(),
                c.getZip(), c.getPhoneNumber1(), c.getPhoneNumber2(), formatSsn(c.getSsn()),
                c.getGovernmentIssuedId(), c.getDateOfBirth(), c.getEftAccountId(),
                c.getPrimaryCardHolderIndicator(), c.getFicoCreditScore(), message);
    }

    /** ACSTSSN is displayed as 999-99-9999. */
    static String formatSsn(Long ssn) {
        if (ssn == null) {
            return null;
        }
        String s = String.format("%09d", ssn);
        return s.substring(0, 3) + "-" + s.substring(3, 5) + "-" + s.substring(5);
    }
}
