package com.aws.carddemo.service;

import static org.assertj.core.api.Assertions.assertThat;

import org.junit.jupiter.api.Test;

class UsStateZipCodesTest {

    @Test
    void stateMustMatchFirstTwoZipDigitsLikeCslkpcdy() {
        assertThat(UsStateZipCodes.isValidCombo("NY", "10001")).isTrue();
        assertThat(UsStateZipCodes.isValidCombo("wa", "98101-1234")).isTrue();
        assertThat(UsStateZipCodes.isValidCombo("WA", "10001")).isFalse();
        assertThat(UsStateZipCodes.isValidCombo("NY", "9")).isFalse();
    }
}
