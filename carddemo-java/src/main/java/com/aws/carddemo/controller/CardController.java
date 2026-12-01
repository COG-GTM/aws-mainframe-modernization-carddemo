package com.aws.carddemo.controller;

import com.aws.carddemo.dto.CardDto;
import com.aws.carddemo.dto.CardUpdateRequest;
import com.aws.carddemo.dto.PageResponse;
import com.aws.carddemo.service.CardService;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.PutMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RequestParam;
import org.springframework.web.bind.annotation.RestController;

/** COCRDLIC (CCLI) / COCRDSLC (CCDL) / COCRDUPC (CCUP). */
@RestController
@RequestMapping("/api/cards")
public class CardController {

    private final CardService cardService;

    public CardController(CardService cardService) {
        this.cardService = cardService;
    }

    @GetMapping
    public PageResponse<CardDto> list(@RequestParam(required = false) String accountId,
                                      @RequestParam(required = false) String cardNumber,
                                      @RequestParam(defaultValue = "0") int page,
                                      @RequestParam(required = false) Integer size) {
        return cardService.list(accountId, cardNumber, page, size);
    }

    @GetMapping("/{cardNumber}")
    public CardDto view(@PathVariable String cardNumber, @RequestParam(required = false) String accountId) {
        return cardService.view(cardNumber, accountId);
    }

    @PutMapping("/{cardNumber}")
    public CardDto update(@PathVariable String cardNumber, @RequestBody CardUpdateRequest request) {
        return cardService.update(cardNumber, request);
    }
}
