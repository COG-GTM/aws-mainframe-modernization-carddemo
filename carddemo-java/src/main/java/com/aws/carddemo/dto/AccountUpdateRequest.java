package com.aws.carddemo.dto;

import java.math.BigDecimal;

/** COACTUPI editable fields. SSN is accepted as 999-99-9999 or 9 digits; phones as (999)999-9999. */
public record AccountUpdateRequest(
        String activeStatus, BigDecimal currentBalance, BigDecimal creditLimit, BigDecimal cashCreditLimit,
        String openDate, String expirationDate, String reissueDate,
        BigDecimal currentCycleCredit, BigDecimal currentCycleDebit, String groupId,
        String firstName, String middleName, String lastName,
        String addressLine1, String addressLine2, String city, String stateCode, String countryCode, String zip,
        String phoneNumber1, String phoneNumber2, String ssn, String governmentIssuedId, String dateOfBirth,
        String eftAccountId, String primaryCardHolderIndicator, Integer ficoCreditScore) {
}
