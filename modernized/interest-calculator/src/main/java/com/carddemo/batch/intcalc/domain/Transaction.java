package com.carddemo.batch.intcalc.domain;

import java.math.BigDecimal;

/** TRAN-RECORD (copybook CVTRA05Y, RECLN 350). */
public record Transaction(
        String tranId,
        String tranTypeCd,
        int tranCatCd,
        String source,
        String description,
        BigDecimal amount,
        long merchantId,
        String merchantName,
        String merchantCity,
        String merchantZip,
        String cardNum,
        String origTs,
        String procTs) {
}
