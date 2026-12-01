package com.aws.carddemo.dto;

import java.math.BigDecimal;

public record BillPaymentResponse(Long accountId, BigDecimal currentBalance, String transactionId,
                                  BigDecimal amountPaid, String message) {
}
