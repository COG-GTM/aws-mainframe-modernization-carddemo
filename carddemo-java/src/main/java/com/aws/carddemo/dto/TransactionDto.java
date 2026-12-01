package com.aws.carddemo.dto;

import com.aws.carddemo.domain.Transaction;
import java.math.BigDecimal;

/** COTRN01 detail / COTRN00 list row. */
public record TransactionDto(String transactionId, String cardNumber, String typeCode, Integer categoryCode,
                             String source, String description, BigDecimal amount, Long merchantId,
                             String merchantName, String merchantCity, String merchantZip,
                             String originalTimestamp, String processedTimestamp) {

    public static TransactionDto of(Transaction t) {
        return new TransactionDto(t.getTransactionId(), t.getCardNumber(), t.getTypeCode(), t.getCategoryCode(),
                t.getSource(), t.getDescription(), t.getAmount(), t.getMerchantId(), t.getMerchantName(),
                t.getMerchantCity(), t.getMerchantZip(), t.getOriginalTimestamp(), t.getProcessedTimestamp());
    }
}
