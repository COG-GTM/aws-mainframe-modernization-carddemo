package com.carddemo.account;

import static com.carddemo.account.VsamFixtures.date;
import static com.carddemo.account.VsamFixtures.key;
import static com.carddemo.account.VsamFixtures.money;
import static com.carddemo.account.VsamFixtures.num;
import static com.carddemo.account.VsamFixtures.records;
import static com.carddemo.account.VsamFixtures.text;
import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import com.carddemo.common.testsupport.CarddemoPostgres;
import java.math.BigDecimal;
import java.util.List;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.dao.DataIntegrityViolationException;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;

/** s3.1: ACCTDATA (CVACT01Y), CUSTDATA (CVCUS01Y) and CARDXREF (CVACT03Y) load into the account schema. */
@SpringBootTest(webEnvironment = SpringBootTest.WebEnvironment.NONE)
class AccountVsamSchemaIT {

    @DynamicPropertySource
    static void database(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "account");
    }

    @Autowired
    JdbcTemplate jdbc;

    @BeforeEach
    void load() {
        jdbc.execute("TRUNCATE accounts, customers, card_xref RESTART IDENTITY");
        for (String r : records("acctdata.txt")) {
            jdbc.update("INSERT INTO accounts (acct_id, active_status, curr_bal, credit_limit, cash_credit_limit,"
                    + " open_date, expiration_date, reissue_date, curr_cyc_credit, curr_cyc_debit, addr_zip, group_id)"
                    + " VALUES (?,?,?,?,?,?,?,?,?,?,?,?)",
                    num(r, 0, 11), text(r, 11, 1), money(r, 12, 12), money(r, 24, 12), money(r, 36, 12),
                    date(r, 48), date(r, 58), date(r, 68), money(r, 78, 12), money(r, 90, 12),
                    text(r, 102, 10), text(r, 112, 10));
        }
        for (String r : records("custdata.txt")) {
            jdbc.update("INSERT INTO customers (cust_id, first_name, middle_name, last_name, addr_line_1, addr_line_2,"
                    + " addr_line_3, addr_state_cd, addr_country_cd, addr_zip, phone_num_1, phone_num_2, ssn,"
                    + " govt_issued_id, dob, eft_account_id, pri_card_holder_ind, fico_credit_score)"
                    + " VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)",
                    num(r, 0, 9), text(r, 9, 25), text(r, 34, 25), text(r, 59, 25), text(r, 84, 50),
                    text(r, 134, 50), text(r, 184, 50), text(r, 234, 2), text(r, 236, 3), text(r, 239, 10),
                    text(r, 249, 15), text(r, 264, 15), num(r, 279, 9), text(r, 288, 20), date(r, 308),
                    text(r, 318, 10), text(r, 328, 1), num(r, 329, 3));
        }
        for (String r : records("cardxref.txt")) {
            jdbc.update("INSERT INTO card_xref (card_num, cust_id, acct_id) VALUES (?,?,?)",
                    key(r, 0, 16), num(r, 16, 9), num(r, 25, 11));
        }
    }

    @Test
    void sampleDatasetsLoadCompletely() {
        assertThat(count("accounts")).isEqualTo(records("acctdata.txt").size());
        assertThat(count("customers")).isEqualTo(records("custdata.txt").size());
        assertThat(count("card_xref")).isEqualTo(records("cardxref.txt").size());
        assertThat(jdbc.queryForObject("SELECT count(*) FROM accounts WHERE open_date IS NULL"
                + " OR expiration_date IS NULL OR reissue_date IS NULL", Long.class)).isZero();
        assertThat(jdbc.queryForObject("SELECT count(*) FROM customers WHERE dob IS NULL", Long.class)).isZero();
    }

    @Test
    void moneyKeepsEveryCent() {
        BigDecimal fileTotal = records("acctdata.txt").stream().map(r -> money(r, 12, 12))
                .reduce(BigDecimal.ZERO, BigDecimal::add);
        assertThat(jdbc.queryForObject("SELECT sum(curr_bal) FROM accounts", BigDecimal.class))
                .isEqualByComparingTo(fileTotal);
        jdbc.update("UPDATE accounts SET curr_bal = ? WHERE acct_id = 1", new BigDecimal("-9999999999.99"));
        assertThat(jdbc.queryForObject("SELECT curr_bal FROM accounts WHERE acct_id = 1", BigDecimal.class))
                .isEqualByComparingTo("-9999999999.99");
    }

    @Test
    void primaryKeyOrderIsKsdsOrder() {
        List<String> fileOrder = records("acctdata.txt").stream().map(r -> r.substring(0, 11)).toList();
        assertThat(jdbc.queryForList("SELECT lpad(acct_id::text, 11, '0') FROM accounts ORDER BY acct_id",
                String.class)).isEqualTo(fileOrder);
        List<String> xrefOrder = records("cardxref.txt").stream().map(r -> key(r, 0, 16)).toList();
        assertThat(jdbc.queryForList("SELECT card_num FROM card_xref ORDER BY card_num", String.class))
                .isEqualTo(xrefOrder);
    }

    @Test
    void keysRejectDuplicatesAndOutOfPictureValues() {
        assertThatThrownBy(() -> jdbc.update("INSERT INTO card_xref (card_num, cust_id, acct_id)"
                + " SELECT card_num, cust_id, acct_id FROM card_xref LIMIT 1"))
                .isInstanceOf(DataIntegrityViolationException.class);
        assertThatThrownBy(() -> jdbc.update("UPDATE accounts SET acct_id = 100000000000 WHERE acct_id = 1"))
                .isInstanceOf(DataIntegrityViolationException.class);
        assertThatThrownBy(() -> jdbc.update("UPDATE customers SET fico_credit_score = 1000"))
                .isInstanceOf(DataIntegrityViolationException.class);
    }

    @Test
    void cxacaixReturnsDuplicateAccountIdsInInsertionOrder() {
        long acct = jdbc.queryForObject("SELECT acct_id FROM card_xref ORDER BY card_num LIMIT 1", Long.class);
        jdbc.update("INSERT INTO card_xref (card_num, cust_id, acct_id) VALUES ('9999999999999999', 1, ?)", acct);
        jdbc.update("INSERT INTO card_xref (card_num, cust_id, acct_id) VALUES ('0000000000000000', 1, ?)", acct);
        List<String> byAix = jdbc.queryForList(
                "SELECT card_num FROM card_xref WHERE acct_id = ? ORDER BY acct_id, insert_seq", String.class, acct);
        assertThat(byAix).hasSize(3).endsWith("9999999999999999", "0000000000000000");
        assertThat(indexDef("card_xref_acct_aix")).doesNotContain("UNIQUE").contains("(acct_id, insert_seq)");
    }

    @Test
    void textKeysUseByteOrderCollation() {
        assertThat(collation("card_xref", "card_num")).isEqualTo("C");
        jdbc.update("INSERT INTO card_xref (card_num, cust_id, acct_id) VALUES ('a', 1, 1), ('B', 1, 1)");
        assertThat(jdbc.queryForList("SELECT card_num FROM card_xref WHERE card_num IN ('a', 'B') ORDER BY card_num",
                String.class)).containsExactly("B", "a");
    }

    private long count(String table) {
        return jdbc.queryForObject("SELECT count(*) FROM " + table, Long.class);
    }

    private String indexDef(String index) {
        return jdbc.queryForObject("SELECT indexdef FROM pg_indexes WHERE indexname = ?", String.class, index);
    }

    private String collation(String table, String column) {
        return jdbc.queryForObject("SELECT collation_name FROM information_schema.columns"
                + " WHERE table_schema = 'account' AND table_name = ? AND column_name = ?", String.class, table, column);
    }
}
