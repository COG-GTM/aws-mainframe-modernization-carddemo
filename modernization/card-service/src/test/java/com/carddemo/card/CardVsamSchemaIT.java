package com.carddemo.card;

import static com.carddemo.card.VsamFixtures.date;
import static com.carddemo.card.VsamFixtures.key;
import static com.carddemo.card.VsamFixtures.num;
import static com.carddemo.card.VsamFixtures.records;
import static com.carddemo.card.VsamFixtures.text;
import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import com.carddemo.common.testsupport.CarddemoPostgres;
import java.util.List;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.dao.DataIntegrityViolationException;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;

/** s3.1: CARDDATA (CVACT02Y) loads into the card schema; CARDAIX becomes a non-unique (acct_id, insert_seq) index. */
@SpringBootTest(webEnvironment = SpringBootTest.WebEnvironment.NONE)
class CardVsamSchemaIT {

    @DynamicPropertySource
    static void database(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "card");
    }

    @Autowired
    JdbcTemplate jdbc;

    @BeforeEach
    void load() {
        jdbc.execute("TRUNCATE cards RESTART IDENTITY");
        for (String r : records("carddata.txt")) {
            jdbc.update("INSERT INTO cards (card_num, acct_id, embossed_name, expiration_date, active_status)"
                    + " VALUES (?,?,?,?,?)",
                    key(r, 0, 16), num(r, 16, 11), text(r, 30, 50), date(r, 80), text(r, 90, 1));
        }
    }

    @Test
    void sampleDatasetLoadsInKsdsOrder() {
        List<String> fileOrder = records("carddata.txt").stream().map(r -> key(r, 0, 16)).toList();
        assertThat(jdbc.queryForList("SELECT card_num FROM cards ORDER BY card_num", String.class))
                .isEqualTo(fileOrder);
        assertThat(jdbc.queryForObject("SELECT count(*) FROM cards WHERE expiration_date IS NULL", Long.class))
                .isZero();
        assertThat(jdbc.queryForObject("SELECT min(version) FROM cards", Long.class)).isZero();
        // CARD-CVV-CD is not stored (d-cvv-storage, PCI DSS 3.3.1.2).
        assertThat(jdbc.queryForObject("SELECT count(*) FROM information_schema.columns"
                + " WHERE table_name = 'cards' AND column_name LIKE '%cvv%'", Long.class)).isZero();
    }

    @Test
    void cardaixReturnsDuplicateAccountIdsInInsertionOrder() {
        long acct = jdbc.queryForObject("SELECT acct_id FROM cards ORDER BY card_num LIMIT 1", Long.class);
        jdbc.update("INSERT INTO cards (card_num, acct_id) VALUES ('9999999999999999', ?)", acct);
        jdbc.update("INSERT INTO cards (card_num, acct_id) VALUES ('0000000000000000', ?)", acct);
        assertThat(jdbc.queryForList("SELECT card_num FROM cards WHERE acct_id = ? ORDER BY acct_id, insert_seq",
                String.class, acct)).hasSize(3).endsWith("9999999999999999", "0000000000000000");
        assertThat(jdbc.queryForObject("SELECT indexdef FROM pg_indexes WHERE indexname = 'cards_acct_aix'",
                String.class)).doesNotContain("UNIQUE").contains("(acct_id, insert_seq)");
    }

    @Test
    void keyIsUniqueAndByteOrdered() {
        assertThatThrownBy(() -> jdbc.update("INSERT INTO cards (card_num, acct_id)"
                + " SELECT card_num, acct_id FROM cards LIMIT 1"))
                .isInstanceOf(DataIntegrityViolationException.class);
        jdbc.update("INSERT INTO cards (card_num, acct_id) VALUES ('a', 1), ('B', 1)");
        assertThat(jdbc.queryForList("SELECT card_num FROM cards WHERE card_num IN ('a', 'B') ORDER BY card_num",
                String.class)).containsExactly("B", "a");
    }
}
