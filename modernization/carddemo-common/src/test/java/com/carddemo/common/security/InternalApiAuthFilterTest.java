package com.carddemo.common.security;

import static org.assertj.core.api.Assertions.assertThat;

import org.junit.jupiter.api.Test;

class InternalApiAuthFilterTest {

    @Test
    void rejectedTokenDetailsCannotForgeLogLines() {
        assertThat(InternalApiAuthFilter.printable("Header \"typ\" svc\r\nWARN forged\u0000"))
                .isEqualTo("Header \"typ\" svc??WARN forged?");
        assertThat(InternalApiAuthFilter.printable(null)).isNull();
        assertThat(InternalApiAuthFilter.printable("/internal/v1/accounts/00000000011/cards/4111111111111111x/1234567890"))
                .isEqualTo("/internal/v1/accounts/****/cards/****x/1234567890");
    }
}
