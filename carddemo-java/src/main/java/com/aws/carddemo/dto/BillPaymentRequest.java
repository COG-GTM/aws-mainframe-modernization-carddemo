package com.aws.carddemo.dto;

/** COBIL0AI: ACTIDIN + CONFIRM (Y/N). */
public record BillPaymentRequest(String accountId, String confirm) {
}
