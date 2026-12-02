package com.carddemo.transaction;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import com.carddemo.common.testsupport.CarddemoPostgres;
import com.carddemo.transaction.domain.DisclosureGroup;
import com.carddemo.transaction.domain.DisclosureGroupId;
import com.carddemo.transaction.domain.DisclosureGroupRepository;
import com.carddemo.transaction.domain.TranCatBalance;
import com.carddemo.transaction.domain.TranCatBalanceId;
import com.carddemo.transaction.domain.TranCatBalanceRepository;
import com.carddemo.transaction.domain.TranCategory;
import com.carddemo.transaction.domain.TranCategoryId;
import com.carddemo.transaction.domain.TranCategoryRepository;
import com.carddemo.transaction.domain.TranType;
import com.carddemo.transaction.domain.TranTypeRepository;
import com.carddemo.transaction.domain.Transaction;
import com.carddemo.transaction.domain.TransactionRepository;
import java.math.BigDecimal;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.dao.DataIntegrityViolationException;
import org.springframework.dao.OptimisticLockingFailureException;
import org.springframework.data.domain.Limit;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;

/**
 * s3.2: transaction-schema entities against the Flyway-built tables (ddl-auto=validate), the {@code TRAN-PROC-TS}
 * alternate index, the TRANSACT browse, TCATBALF key order and lock, and the reference-data lookups.
 */
@SpringBootTest(webEnvironment = SpringBootTest.WebEnvironment.NONE)
class TransactionRepositoriesIT {

    @DynamicPropertySource
    static void database(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "transaction");
    }

    @Autowired
    JdbcTemplate jdbc;

    @Autowired
    TransactionRepository transactions;

    @Autowired
    TranCatBalanceRepository balances;

    @Autowired
    DisclosureGroupRepository groups;

    @Autowired
    TranTypeRepository types;

    @Autowired
    TranCategoryRepository categories;

    @BeforeEach
    void clear() {
        jdbc.execute("TRUNCATE transactions, tran_cat_balances, disclosure_groups, tran_types, tran_categories"
                + " RESTART IDENTITY");
    }

    @Test
    void procTsRangeKeepsVerbatimTimestampsAndDuplicateInsertionOrder() {
        transactions.save(tran("0000000000000005", "2022-06-10 09:15:00.000000"));
        transactions.save(tran("0000000000000001", "2022-06-11 00:00:00.000000"));
        transactions.save(tran("0000000000000009", "2022-06-10 09:15:00.000000"));
        transactions.save(tran("0000000000000002", "2022-06-09 23:59:59.999999"));
        Transaction saved = transactions.save(tran("0000000000000003", "2022-06-10 00:00:00.000000"));
        assertThat(saved.getInsertSeq()).isNotNull();

        assertThat(transactions.findAllByProcTsBetween("2022-06-10 00:00:00.000000", "2022-06-10 23:59:59.999999"))
                .extracting(Transaction::getTranId)
                .containsExactly("0000000000000003", "0000000000000005", "0000000000000009");
        assertThat(transactions.findAllByProcTsBetween("2022-06-12", "2022-06-13")).isEmpty();

        Transaction read = transactions.findById("0000000000000002").orElseThrow();
        assertThat(read.getProcTs()).hasSize(26).isEqualTo("2022-06-09 23:59:59.999999");
        assertThat(read.getAmt()).isEqualByComparingTo("-123456789.01");
    }

    @Test
    void reportReadFiltersOnProcDateAndSortsByCard() {
        transactions.save(tran("0000000000000004", "2022-06-10 23:59:59.999999", "4000000000000002"));
        transactions.save(tran("0000000000000006", "2022-06-11 08:00:00.000000", "4000000000000001"));
        transactions.save(tran("0000000000000003", "2022-06-10 01:00:00.000000", "4000000000000002"));
        transactions.save(tran("0000000000000001", "2022-06-10 12:00:00.000000", "4000000000000003"));
        transactions.save(tran("0000000000000002", "2022-06-09 12:00:00.000000", "4000000000000001"));
        transactions.save(tran("0000000000000005", "2022-06-12 00:00:00.000000", "4000000000000001"));

        assertThat(transactions.findAllForReport("2022-06-10", "2022-06-11")).extracting(Transaction::getTranId)
                .containsExactly("0000000000000006", "0000000000000003", "0000000000000004", "0000000000000001");
    }

    @Test
    void writeOfExistingTranIdFailsInsteadOfOverwriting() {
        transactions.save(tran("0000000000000007", "2022-06-10 09:15:00.000000"));
        Transaction duplicate = tran("0000000000000007", "2022-06-11 09:15:00.000000");
        assertThatThrownBy(() -> transactions.save(duplicate)).isInstanceOf(DataIntegrityViolationException.class);
        assertThat(transactions.findById("0000000000000007").orElseThrow().getProcTs())
                .isEqualTo("2022-06-10 09:15:00.000000");
    }

    @Test
    void amountsTruncateLikeACobolMove() {
        Transaction t = tran("0000000000000008", "2022-06-10 09:15:00.000000");
        t.setAmt(new BigDecimal("-10.019"));
        assertThat(t.getAmt()).isEqualTo(new BigDecimal("-10.01"));
        t.setAmt(new BigDecimal("1234567890.12"));
        assertThat(t.getAmt()).isEqualTo(new BigDecimal("234567890.12"));
        t.setAmt(new BigDecimal("-10.019"));
        transactions.save(t);
        assertThat(transactions.findById("0000000000000008").orElseThrow().getAmt()).isEqualTo(new BigDecimal("-10.01"));
    }

    @Test
    void browsePagesFollowTranIdOrder() {
        for (String id : new String[] {"0000000000000003", "0000000000000001", "0000000000000002"}) {
            transactions.save(tran(id, "2022-06-10 09:15:00.000000"));
        }
        assertThat(transactions.findByTranIdGreaterThanEqualOrderByTranIdAsc("0000000000000002", Limit.of(5)))
                .extracting(Transaction::getTranId).containsExactly("0000000000000002", "0000000000000003");
        assertThat(transactions.findByTranIdLessThanOrderByTranIdDesc("0000000000000003", Limit.of(1)))
                .extracting(Transaction::getTranId).containsExactly("0000000000000002");
    }

    @Test
    void tcatbalReadsInKeyOrderAndRejectsStaleRewrite() {
        balances.save(balance(2L, "01", (short) 1));
        balances.save(balance(1L, "02", (short) 1));
        balances.save(balance(1L, "01", (short) 2));

        assertThat(balances.findAllInKeyOrder()).extracting(TranCatBalance::getId).containsExactly(
                new TranCatBalanceId(1L, "01", (short) 2), new TranCatBalanceId(1L, "02", (short) 1),
                new TranCatBalanceId(2L, "01", (short) 1));

        TranCatBalanceId key = new TranCatBalanceId(1L, "02", (short) 1);
        TranCatBalance first = balances.findById(key).orElseThrow();
        TranCatBalance second = balances.findById(key).orElseThrow();
        first.setBalance(new BigDecimal("10.50"));
        assertThat(balances.save(first).getVersion()).isEqualTo(1L);
        second.setBalance(new BigDecimal("99.00"));
        assertThatThrownBy(() -> balances.save(second)).isInstanceOf(OptimisticLockingFailureException.class);
        assertThat(balances.findById(key).orElseThrow().getBalance()).isEqualByComparingTo("10.50");
    }

    @Test
    void referenceDataLooksUpByKey() {
        DisclosureGroup dflt = new DisclosureGroup(new DisclosureGroupId("DEFAULT", "01", (short) 1));
        dflt.setIntRate(new BigDecimal("15.00"));
        groups.save(dflt);
        TranType type = new TranType("01");
        type.setDescription("Purchase");
        types.save(type);
        TranCategory cat = new TranCategory(new TranCategoryId("01", (short) 1));
        cat.setDescription("Regular Sales Draft");
        categories.save(cat);

        assertThat(groups.findById(new DisclosureGroupId("DEFAULT", "01", (short) 1))).get()
                .extracting(DisclosureGroup::getIntRate).isEqualTo(new BigDecimal("15.00"));
        assertThat(groups.findById(new DisclosureGroupId("A000000000", "01", (short) 1))).isEmpty();
        assertThat(types.findById("01")).get().extracting(TranType::getDescription).isEqualTo("Purchase");
        assertThat(categories.findById(new TranCategoryId("01", (short) 1))).get()
                .extracting(TranCategory::getDescription).isEqualTo("Regular Sales Draft");
    }

    private static Transaction tran(String id, String procTs) {
        return tran(id, procTs, "4000000000000001");
    }

    private static Transaction tran(String id, String procTs, String cardNum) {
        Transaction t = new Transaction(id);
        t.setCardNum(cardNum);
        t.setTypeCd("01");
        t.setCatCd((short) 1);
        t.setAmt(new BigDecimal("-123456789.01"));
        t.setMerchantId(800000001L);
        t.setOrigTs(procTs);
        t.setProcTs(procTs);
        return t;
    }

    private static TranCatBalance balance(long acctId, String typeCd, short catCd) {
        TranCatBalance b = new TranCatBalance(new TranCatBalanceId(acctId, typeCd, catCd));
        b.setBalance(BigDecimal.ZERO);
        return b;
    }
}
