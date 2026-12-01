package com.aws.carddemo.service;

/** Outcome of validating/posting one DALYTRAN record (WS-VALIDATION-FAIL-REASON = 0 when posted). */
public record PostingResult(String transactionId, int reasonCode, String reasonDescription) {

    public boolean posted() {
        return reasonCode == 0;
    }
}
