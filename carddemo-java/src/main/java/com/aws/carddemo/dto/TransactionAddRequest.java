package com.aws.carddemo.dto;

/**
 * COTRN2AI fields, kept as strings so the original field edits (numeric checks, amount format
 * -99999999.99, YYYY-MM-DD dates) are applied exactly as COTRN02C does.
 */
public record TransactionAddRequest(String accountId, String cardNumber, String typeCode, String categoryCode,
                                    String source, String description, String amount, String originalDate,
                                    String processedDate, String merchantId, String merchantName,
                                    String merchantCity, String merchantZip, String confirm) {
}
