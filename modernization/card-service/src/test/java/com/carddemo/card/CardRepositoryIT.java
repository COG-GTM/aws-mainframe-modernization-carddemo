package com.carddemo.card;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import com.carddemo.card.domain.Card;
import com.carddemo.card.domain.CardRepository;
import com.carddemo.common.testsupport.CarddemoPostgres;
import java.time.LocalDate;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.dao.OptimisticLockingFailureException;
import org.springframework.data.domain.Limit;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;

/** s3.2: {@link Card} against the Flyway-built {@code card.cards} (ddl-auto=validate), CARDAIX and the browse finders. */
@SpringBootTest(webEnvironment = SpringBootTest.WebEnvironment.NONE)
class CardRepositoryIT {

    @DynamicPropertySource
    static void database(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "card");
    }

    @Autowired
    JdbcTemplate jdbc;

    @Autowired
    CardRepository cards;

    @BeforeEach
    void clear() {
        jdbc.execute("TRUNCATE cards RESTART IDENTITY");
        cards.save(card("4000000000000009", 7L));
        cards.save(card("4000000000000002", 8L));
        cards.save(card("4000000000000001", 7L));
        cards.save(card("4000000000000005", 7L));
    }

    @Test
    void cardaixReturnsDuplicatesInInsertionOrder() {
        assertThat(cards.findAllByAcctId(7L)).extracting(Card::getCardNum)
                .containsExactly("4000000000000009", "4000000000000001", "4000000000000005");
        assertThat(cards.findAllByAcctId(8L)).extracting(Card::getCardNum).containsExactly("4000000000000002");
        assertThat(cards.findAllByAcctId(9L)).isEmpty();
    }

    @Test
    void browsePagesFollowCardNumberOrder() {
        assertThat(cards.findByCardNumGreaterThanEqualOrderByCardNumAsc("4000000000000002", Limit.of(2)))
                .extracting(Card::getCardNum).containsExactly("4000000000000002", "4000000000000005");
        assertThat(cards.findByCardNumLessThanOrderByCardNumDesc("4000000000000009", Limit.of(2)))
                .extracting(Card::getCardNum).containsExactly("4000000000000005", "4000000000000002");
        assertThat(cards.findById("4000000000000001")).get().extracting(Card::getExpirationDate)
                .isEqualTo(LocalDate.of(2025, 3, 31));
    }

    @Test
    void staleRewriteIsRejectedByVersion() {
        Card first = cards.findById("4000000000000001").orElseThrow();
        Card second = cards.findById("4000000000000001").orElseThrow();
        first.setActiveStatus("N");
        assertThat(cards.save(first).getVersion()).isEqualTo(1L);
        second.setEmbossedName("CHANGED");
        assertThatThrownBy(() -> cards.save(second)).isInstanceOf(OptimisticLockingFailureException.class);
    }

    private static Card card(String cardNum, long acctId) {
        Card c = new Card(cardNum);
        c.setAcctId(acctId);
        c.setActiveStatus("Y");
        c.setExpirationDate(LocalDate.of(2025, 3, 31));
        return c;
    }
}
