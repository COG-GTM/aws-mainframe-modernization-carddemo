package com.aws.carddemo.dto;

/** COCRDUPI: account id (must match the card), embossed name, status, expiry month/year. */
public record CardUpdateRequest(String accountId, String embossedName, String activeStatus,
                                Integer expiryMonth, Integer expiryYear) {
}
