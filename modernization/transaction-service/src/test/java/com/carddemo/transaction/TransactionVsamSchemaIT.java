package com.carddemo.transaction;

import static com.carddemo.transaction.VsamFixtures.key;
import static com.carddemo.transaction.VsamFixtures.money;
import static com.carddemo.transaction.VsamFixtures.num;
import static com.carddemo.transaction.VsamFixtures.records;
import static com.carddemo.transaction.VsamFixtures.text;
import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import com.carddemo.common.testsupport.CarddemoPostgres;
import java.math.BigDecimal;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.format.DateTimeFormatter;
import java.time.format.DateTimeParseException;
import java.time.format.ResolverStyle;
import java.util.List;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.dao.DataIntegrityViolationException;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;

/**
 * s3.1: TRANTYPE (CVTRA03Y), TRANCATG (CVTRA04Y), TCATBALF (CVTRA01Y), DISCGRP (CVTRA02Y) and TRANSACT (CVTRA05Y,
 * loaded from the DALYTRAN sample, which has the same layout) load into the transaction schema.
 */
@SpringBootTest(webEnvironment = SpringBootTest.WebEnvironment.NONE)
class TransactionVsamSchemaIT {

    private static final DateTimeFormatter FILE_TS = DateTimeFormatter.ofPattern("uuuu-MM-dd HH:mm:ss.SSSSSS")
            .withResolverStyle(ResolverStyle.STRICT);
    private static final DateTimeFormatter DB2_TS = DateTimeFormatter.ofPattern("uuuu-MM-dd-HH.mm.ss.SSSSSS")
            .withResolverStyle(ResolverStyle.STRICT);

    @DynamicPropertySource
    static void database(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "transaction");
    }

    @Autowired
    JdbcTemplate jdbc;

    @BeforeEach
    void load() {
        jdbc.execute("TRUNCATE transactions, tran_cat_balances, disclosure_groups, tran_types, tran_categories"
                + " RESTART IDENTITY");
        for (String r : records("trantype.txt")) {
            jdbc.update("INSERT INTO tran_types VALUES (?,?)", key(r, 0, 2), text(r, 2, 50));
        }
        for (String r : records("trancatg.txt")) {
            jdbc.update("INSERT INTO tran_categories VALUES (?,?,?)", key(r, 0, 2), num(r, 2, 4), text(r, 6, 50));
        }
        for (String r : records("tcatbal.txt")) {
            jdbc.update("INSERT INTO tran_cat_balances VALUES (?,?,?,?)",
                    num(r, 0, 11), key(r, 11, 2), num(r, 13, 4), money(r, 17, 11));
        }
        for (String r : records("discgrp.txt")) {
            jdbc.update("INSERT INTO disclosure_groups VALUES (?,?,?,?)",
                    key(r, 0, 10), key(r, 10, 2), num(r, 12, 4), money(r, 16, 6));
        }
        for (String r : records("dailytran.txt")) {
            jdbc.update("INSERT INTO transactions (tran_id, type_cd, cat_cd, source, description, amt, merchant_id,"
                    + " merchant_name, merchant_city, merchant_zip, card_num, orig_ts, proc_ts, orig_at, proc_at)"
                    + " VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)",
                    key(r, 0, 16), text(r, 16, 2), num(r, 18, 4), text(r, 22, 10), text(r, 32, 100),
                    money(r, 132, 11), num(r, 143, 9), text(r, 152, 50), text(r, 202, 50), text(r, 252, 10),
                    text(r, 262, 16), r.substring(278, 304), r.substring(304, 330),
                    parsed(r.substring(278, 304)), parsed(r.substring(304, 330)));
        }
    }

    /** Rule S: file or DB2 format, or midnight for a date followed by 16 spaces; otherwise null. */
    static LocalDateTime parsed(String ts) {
        for (DateTimeFormatter format : new DateTimeFormatter[] {FILE_TS, DB2_TS}) {
            try {
                return LocalDateTime.parse(ts, format);
            } catch (DateTimeParseException e) {
                // try the next format
            }
        }
        try {
            return ts.substring(10).isBlank() ? LocalDate.parse(ts.substring(0, 10)).atStartOfDay() : null;
        } catch (DateTimeParseException e) {
            return null;
        }
    }

    @Test
    void referenceAndBalanceFilesLoadInCompositeKeyOrder() {
        assertThat(keys("SELECT type_cd FROM tran_types ORDER BY type_cd"))
                .isEqualTo(prefixes("trantype.txt", 2));
        assertThat(keys("SELECT type_cd || lpad(cat_cd::text, 4, '0') FROM tran_categories ORDER BY type_cd, cat_cd"))
                .isEqualTo(prefixes("trancatg.txt", 6));
        assertThat(keys("SELECT lpad(acct_id::text, 11, '0') || type_cd || lpad(cat_cd::text, 4, '0')"
                + " FROM tran_cat_balances ORDER BY acct_id, type_cd, cat_cd")).isEqualTo(prefixes("tcatbal.txt", 17));
        assertThat(keys("SELECT rpad(acct_group_id, 10) || type_cd || lpad(cat_cd::text, 4, '0')"
                + " FROM disclosure_groups ORDER BY acct_group_id, type_cd, cat_cd"))
                .isEqualTo(prefixes("discgrp.txt", 16));
        assertThat(jdbc.queryForObject("SELECT int_rate FROM disclosure_groups"
                + " WHERE acct_group_id = 'A000000000' AND type_cd = '01' AND cat_cd = 1", BigDecimal.class))
                .isEqualByComparingTo("15.00");
    }

    @Test
    void transactionsKeepTimestampsVerbatimAndEveryCent() {
        List<String> file = records("dailytran.txt");
        assertThat(keys("SELECT tran_id FROM transactions ORDER BY tran_id"))
                .isEqualTo(file.stream().map(r -> key(r, 0, 16)).sorted().toList());
        assertThat(keys("SELECT orig_ts FROM transactions ORDER BY insert_seq"))
                .isEqualTo(file.stream().map(r -> r.substring(278, 304)).toList());
        assertThat(jdbc.queryForObject("SELECT sum(amt) FROM transactions", BigDecimal.class))
                .isEqualByComparingTo(file.stream().map(r -> money(r, 132, 11)).reduce(BigDecimal.ZERO,
                        BigDecimal::add));
        assertThat(jdbc.queryForObject("SELECT count(*) FROM transactions WHERE orig_at IS NULL", Long.class))
                .isZero();

        String db2 = "2022-06-10-19.27.53.123456";
        String id = key(file.get(0), 0, 16);
        jdbc.update("UPDATE transactions SET proc_ts = ?, proc_at = ? WHERE tran_id = ?", db2, parsed(db2), id);
        assertThat(jdbc.queryForObject("SELECT proc_ts FROM transactions WHERE tran_id = ?", String.class, id))
                .isEqualTo(db2);
        assertThat(jdbc.queryForObject("SELECT proc_at FROM transactions WHERE tran_id = ?", LocalDateTime.class, id))
                .isEqualTo(LocalDateTime.of(2022, 6, 10, 19, 27, 53, 123_456_000));
    }

    @Test
    void parsedTimestampFollowsRuleS() {
        assertThat(parsed("2022-06-10 19:27:53.000000")).isEqualTo(LocalDateTime.of(2022, 6, 10, 19, 27, 53));
        assertThat(parsed("2022-06-10-19.27.53.000001")).isEqualTo(LocalDateTime.of(2022, 6, 10, 19, 27, 53, 1000));
        assertThat(parsed("2022-06-10" + " ".repeat(16))).isEqualTo(LocalDateTime.of(2022, 6, 10, 0, 0));
        assertThat(parsed(" ".repeat(26))).isNull();
        assertThat(parsed("2022-02-30" + " ".repeat(16))).isNull();
        assertThat(parsed("2022-02-30 10:00:00.000000")).isNull();
        assertThat(parsed("2022-02-30-10.00.00.000000")).isNull();
    }

    @Test
    void processedTimestampAixKeepsBlankDuplicatesInInsertionOrder() {
        List<String> blanks = keys("SELECT tran_id FROM transactions WHERE proc_ts = ? ORDER BY proc_ts, insert_seq",
                " ".repeat(26));
        assertThat(blanks).isEqualTo(records("dailytran.txt").stream().map(r -> key(r, 0, 16)).toList());
        assertThat(jdbc.queryForObject("SELECT indexdef FROM pg_indexes WHERE indexname = 'transactions_proc_ts_aix'",
                String.class)).doesNotContain("UNIQUE").contains("(proc_ts, insert_seq)");
    }

    @Test
    void onlineTranIdsComeFromASixteenDigitSequence() {
        String next = jdbc.queryForObject("SELECT lpad(nextval('tran_id_seq')::text, 16, '0')", String.class);
        assertThat(next).hasSize(16).matches("0+1");
        assertThat(jdbc.queryForObject("SELECT max_value FROM pg_sequences WHERE sequencename = 'tran_id_seq'",
                Long.class)).isEqualTo(9_999_999_999_999_999L);
    }

    @Test
    void keysAreUniqueByteOrderedAndPictureChecked() {
        assertThatThrownBy(() -> jdbc.update("INSERT INTO tran_types VALUES ('01', 'dup')"))
                .isInstanceOf(DataIntegrityViolationException.class);
        assertThatThrownBy(() -> jdbc.update("UPDATE tran_categories SET cat_cd = 10000"))
                .isInstanceOf(DataIntegrityViolationException.class);
        jdbc.update("INSERT INTO tran_types VALUES ('a', NULL), ('B', NULL)");
        assertThat(keys("SELECT type_cd FROM tran_types WHERE type_cd IN ('a', 'B') ORDER BY type_cd"))
                .containsExactly("B", "a");
        assertThat(keys("SELECT column_name FROM information_schema.columns WHERE table_schema = 'transaction'"
                + " AND column_name IN ('tran_id', 'type_cd', 'acct_group_id', 'proc_ts')"
                + " AND collation_name IS DISTINCT FROM 'C'")).isEmpty();
    }

    private List<String> keys(String sql, Object... args) {
        return jdbc.queryForList(sql, String.class, args);
    }

    private static List<String> prefixes(String file, int length) {
        return records(file).stream().map(r -> r.substring(0, length)).toList();
    }
}
