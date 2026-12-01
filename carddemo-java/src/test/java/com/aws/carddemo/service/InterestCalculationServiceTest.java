package com.aws.carddemo.service;

import static org.assertj.core.api.Assertions.assertThat;

import com.aws.carddemo.FixedClockConfig;
import com.aws.carddemo.TestFixtures;
import com.aws.carddemo.domain.Account;
import com.aws.carddemo.domain.CardXref;
import com.aws.carddemo.domain.DisclosureGroup;
import com.aws.carddemo.domain.DisclosureGroupId;
import com.aws.carddemo.domain.TranCatBalance;
import com.aws.carddemo.domain.TranCatBalanceId;
import com.aws.carddemo.domain.Transaction;
import com.aws.carddemo.repository.AccountRepository;
import com.aws.carddemo.repository.CardXrefRepository;
import com.aws.carddemo.repository.DisclosureGroupRepository;
import com.aws.carddemo.repository.TranCatBalanceRepository;
import com.aws.carddemo.repository.TransactionRepository;
import java.math.BigDecimal;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.context.annotation.Import;
import org.springframework.transaction.annotation.Transactional;

@SpringBootTest(properties = {"carddemo.seed.enabled=false",
        "spring.datasource.url=jdbc:h2:mem:interest;DB_CLOSE_DELAY=-1;MODE=PostgreSQL"})
@Import(FixedClockConfig.class)
@Transactional
class InterestCalculationServiceTest {

    @Autowired InterestCalculationService service;
    @Autowired AccountRepository accounts;
    @Autowired CardXrefRepository xrefs;
    @Autowired TranCatBalanceRepository balances;
    @Autowired DisclosureGroupRepository groups;
    @Autowired TransactionRepository transactions;

    @BeforeEach
    void setUp() {
        Account a1 = TestFixtures.account(1, "1000.00", "5000.00", "2030-01-01");
        a1.setGroupId("GOLD");
        a1.setCurrentCycleCredit(new BigDecimal("300.00"));
        a1.setCurrentCycleDebit(new BigDecimal("-50.00"));
        accounts.save(a1);
        accounts.save(TestFixtures.account(2, "200.00", "5000.00", "2030-01-01"));
        xrefs.save(new CardXref("1111222233334444", 10L, 1L));
        xrefs.save(new CardXref("5555666677778888", 20L, 2L));
        groups.save(new DisclosureGroup(new DisclosureGroupId("GOLD", "01", 1), new BigDecimal("18.00")));
        groups.save(new DisclosureGroup(new DisclosureGroupId("DEFAULT", "01", 1), new BigDecimal("15.00")));
        groups.save(new DisclosureGroup(new DisclosureGroupId("DEFAULT", "01", 2), new BigDecimal("25.00")));
        groups.save(new DisclosureGroup(new DisclosureGroupId("DEFAULT", "02", 1), new BigDecimal("0.00")));
        balances.save(new TranCatBalance(new TranCatBalanceId(1L, "01", 1), new BigDecimal("1000.00")));
        balances.save(new TranCatBalance(new TranCatBalanceId(1L, "01", 2), new BigDecimal("333.33")));
        balances.save(new TranCatBalance(new TranCatBalanceId(2L, "02", 1), new BigDecimal("500.00")));
    }

    @Test
    void monthlyInterestIsBalanceTimesRateOver1200() {
        assertThat(InterestCalculationService.monthlyInterest(new BigDecimal("1000.00"), new BigDecimal("18.00")))
                .isEqualByComparingTo("15.00");
    }

    @Test
    void monthlyInterestIsTruncatedNotRoundedLikeCobolComputeWithoutRounded() {
        // 333.33 * 25 / 1200 = 6.944375 -> 6.94 ; 100.00 * 23.99 / 1200 = 1.99916 -> 1.99
        assertThat(InterestCalculationService.monthlyInterest(new BigDecimal("333.33"), new BigDecimal("25.00")))
                .isEqualByComparingTo("6.94");
        assertThat(InterestCalculationService.monthlyInterest(new BigDecimal("100.00"), new BigDecimal("23.99")))
                .isEqualByComparingTo("1.99");
    }

    @Test
    void interestIsAddedToBalanceAndCycleTotalsAreReset() {
        var summary = service.run("2024-03-31");

        // account 1: GOLD 01/0001 -> 15.00 ; GOLD 01/0002 missing -> DEFAULT 25% -> 6.94
        Account a1 = accounts.findById(1L).orElseThrow();
        assertThat(a1.getCurrentBalance()).isEqualByComparingTo("1021.94");
        assertThat(a1.getCurrentCycleCredit()).isEqualByComparingTo("0");
        assertThat(a1.getCurrentCycleDebit()).isEqualByComparingTo("0");
        // account 2: rate 0 -> no interest transaction, but cycle totals are still reset
        assertThat(accounts.findById(2L).orElseThrow().getCurrentBalance()).isEqualByComparingTo("200.00");

        assertThat(summary.recordsRead()).isEqualTo(3);
        assertThat(summary.accountsUpdated()).isEqualTo(2);
        assertThat(summary.interestTransactions()).isEqualTo(2);
        assertThat(summary.totalInterest()).isEqualByComparingTo("21.94");
    }

    @Test
    void groupWithoutRateFallsBackToDefaultDisclosureGroup() {
        assertThat(service.interestRate("GOLD", "01", 2)).isEqualByComparingTo("25.00");
        assertThat(service.interestRate("", "01", 1)).isEqualByComparingTo("15.00");
        assertThat(service.interestRate("NONE", "09", 9)).isEqualByComparingTo("0");
    }

    @Test
    void interestTransactionUsesParmDatePrefixedIdTypeZeroOneCategoryFive() {
        service.run("2024-03-31");
        Transaction t = transactions.findById("2024-03-31000001").orElseThrow();
        assertThat(t.getTypeCode()).isEqualTo("01");
        assertThat(t.getCategoryCode()).isEqualTo(5);
        assertThat(t.getSource()).isEqualTo("System");
        assertThat(t.getDescription()).isEqualTo("Int. for a/c 00000000001");
        assertThat(t.getAmount()).isEqualByComparingTo("15.00");
        assertThat(t.getCardNumber()).isEqualTo("1111222233334444");
        assertThat(t.getProcessedTimestamp()).isEqualTo("2024-03-15-10.20.30.450000");
        assertThat(transactions.findById("2024-03-31000002").orElseThrow().getAmount()).isEqualByComparingTo("6.94");
    }
}
