package com.aws.carddemo.service;

import com.aws.carddemo.domain.Card;
import com.aws.carddemo.dto.CardDto;
import com.aws.carddemo.dto.CardUpdateRequest;
import com.aws.carddemo.dto.PageResponse;
import com.aws.carddemo.exception.CardDemoException;
import com.aws.carddemo.repository.CardRepository;
import com.aws.carddemo.util.CobolDates;
import com.aws.carddemo.util.CobolText;
import java.time.LocalDate;
import java.util.regex.Pattern;
import org.springframework.data.domain.Page;
import org.springframework.data.domain.PageRequest;
import org.springframework.data.domain.Sort;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

/** COCRDLIC (card list), COCRDSLC (card detail), COCRDUPC (card update). */
@Service
public class CardService {

    /** WS-MAX-SCREEN-LINES in COCRDLIC. */
    public static final int LIST_PAGE_SIZE = 7;
    private static final Pattern NAME = Pattern.compile("[A-Za-z ]+");

    private final CardRepository cards;

    public CardService(CardRepository cards) {
        this.cards = cards;
    }

    @Transactional(readOnly = true)
    public PageResponse<CardDto> list(String accountId, String cardNumber, int page, Integer size) {
        Long acct = optionalAccount(accountId);
        String card = optionalCard(cardNumber);
        PageRequest pr = PageRequest.of(Math.max(page, 0), size == null ? LIST_PAGE_SIZE : Math.min(Math.max(size, 1), PageResponse.MAX_PAGE_SIZE),
                Sort.by("cardNumber"));
        Page<Card> result;
        if (card != null) {
            Card c = cards.findById(card).filter(x -> acct == null || acct.equals(x.getAccountId())).orElse(null);
            boolean onPage = c != null && pr.getOffset() == 0;
            result = new org.springframework.data.domain.PageImpl<>(onPage ? java.util.List.of(c)
                    : java.util.List.of(), pr, c == null ? 0 : 1);
        } else if (acct != null) {
            result = cards.findByAccountId(acct, pr);
        } else {
            result = cards.findAll(pr);
        }
        String msg = result.isEmpty() ? "NO RECORDS FOUND FOR THIS SEARCH CONDITION." : null;
        return PageResponse.of(result.map(CardDto::of), msg);
    }

    @Transactional(readOnly = true)
    public CardDto view(String cardNumber, String accountId) {
        return CardDto.of(read(cardNumber, accountId));
    }

    @Transactional
    public CardDto update(String cardNumber, CardUpdateRequest req) {
        Card card = read(cardNumber, req.accountId());
        String name = req.embossedName();
        if (CobolText.isBlank(name)) {
            throw CardDemoException.invalid("Card name not provided");
        }
        if (!NAME.matcher(name).matches()) {
            throw CardDemoException.invalid("Card name can only contain alphabets and spaces");
        }
        if (CobolText.isBlank(req.activeStatus())) {
            throw CardDemoException.invalid("Card Active Status must be Y or N");
        }
        if (!"Y".equals(req.activeStatus()) && !"N".equals(req.activeStatus())) {
            throw CardDemoException.invalid("Card Active Status must be Y or N");
        }
        if (req.expiryMonth() == null || req.expiryMonth() < 1 || req.expiryMonth() > 12) {
            throw CardDemoException.invalid("Card expiry month must be between 1 and 12");
        }
        if (req.expiryYear() == null || req.expiryYear() < 1950 || req.expiryYear() > 2099) {
            throw CardDemoException.invalid("Invalid card expiry year");
        }
        // The day of month is not editable on the screen; it is carried over from the stored date.
        LocalDate old = CobolDates.parse(card.getExpirationDate());
        int day = old == null ? 1 : old.getDayOfMonth();
        LocalDate first = LocalDate.of(req.expiryYear(), req.expiryMonth(), 1);
        String newExpiry = first.withDayOfMonth(Math.min(day, first.lengthOfMonth())).toString();
        String newName = CobolText.upper(name.trim());

        if (newName.equals(CobolText.rtrim(card.getEmbossedName())) && req.activeStatus().equals(card.getActiveStatus())
                && newExpiry.equals(card.getExpirationDate())) {
            throw CardDemoException.invalid("No change detected with respect to values fetched.");
        }
        card.setEmbossedName(newName);
        card.setActiveStatus(req.activeStatus());
        card.setExpirationDate(newExpiry);
        return CardDto.of(cards.save(card));
    }

    /** 9100-GETCARD-BYACCTCARD: card must exist and, if supplied, belong to the account. */
    private Card read(String cardNumber, String accountId) {
        String card = optionalCard(cardNumber);
        if (card == null) {
            throw CardDemoException.invalid("Card number not provided");
        }
        Long acct = optionalAccount(accountId);
        return cards.findById(card)
                .filter(c -> acct == null || acct.equals(c.getAccountId()))
                .orElseThrow(() -> CardDemoException.notFound("Did not find cards for this search condition"));
    }

    private static Long optionalAccount(String accountId) {
        if (CobolText.isBlank(accountId)) {
            return null;
        }
        String v = accountId.trim();
        if (!CobolText.isNumeric(v) || v.length() > 11 || Long.parseLong(v) == 0) {
            throw CardDemoException.invalid("Account number must be a non zero 11 digit number");
        }
        return Long.parseLong(v);
    }

    private static String optionalCard(String cardNumber) {
        if (CobolText.isBlank(cardNumber)) {
            return null;
        }
        String v = cardNumber.trim();
        if (!CobolText.isNumeric(v) || v.length() != 16) {
            throw CardDemoException.invalid("Card number if supplied must be a 16 digit number");
        }
        return v;
    }
}
