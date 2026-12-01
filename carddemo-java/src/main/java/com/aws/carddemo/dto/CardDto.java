package com.aws.carddemo.dto;

import com.aws.carddemo.domain.Card;

/** COCRDLI list row / COCRDSL detail. CVV is never returned. */
public record CardDto(String cardNumber, Long accountId, String embossedName, String expirationDate,
                      String activeStatus) {

    public static CardDto of(Card c) {
        return new CardDto(c.getCardNumber(), c.getAccountId(), c.getEmbossedName(), c.getExpirationDate(),
                c.getActiveStatus());
    }
}
