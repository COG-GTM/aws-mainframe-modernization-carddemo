package com.aws.carddemo.service;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import com.aws.carddemo.FixedClockConfig;
import com.aws.carddemo.TestFixtures;
import com.aws.carddemo.domain.Account;
import com.aws.carddemo.domain.CardXref;
import com.aws.carddemo.domain.TranCatBalance;
import com.aws.carddemo.domain.TranCatBalanceId;
import com.aws.carddemo.repository.AccountRepository;
import com.aws.carddemo.repository.CardXrefRepository;
import com.aws.carddemo.repository.DailyRejectRepository;
import com.aws.carddemo.repository.TranCatBalanceRepository;
import com.aws.carddemo.repository.TransactionRepository;
import java.math.BigDecimal;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.context.annotation.Import;
import org.springframework.dao.DataIntegrityViolationException;
import org.springframework.transaction.annotation.Transactional;

@SpringBootTest(properties = {"carddemo.seed.enabled=false",
        "spring.datasource.url=jdbc:h2:mem:posting;DB_CLOSE_DELAY=-1;MODE=PostgreSQL"})
@Import(FixedClockConfig.class)
@Transactional
class TransactionPostingServiceTest {

    static final String CARD = "4111111111111111";
    static final String TS = "2024-03-01 12:00:00.000000";

    @Autowired TransactionPostingService service;
    @Autowired AccountRepository accounts;
    @Autowired CardXrefRepository xrefs;
    @Autowired TranCatBalanceRepository balances;
    @Autowired TransactionRepository transactions;
    @Autowired DailyRejectRepository rejects;

    @BeforeEach
    void setUp() {
        Account a = TestFixtures.account(1, "100.00", "1000.00", "2025-12-31");
        a.setCurrentCycleCredit(new BigDecimal("500.00"));
        a.setCurrentCycleDebit(new BigDecimal("-100.00"));
        accounts.save(a);
        xrefs.save(new CardXref(CARD, 11L, 1L));
        xrefs.save(new CardXref("4999999999999999", 12L, 404L));
        balances.save(new TranCatBalance(new TranCatBalanceId(1L, "01", 1), new BigDecimal("50.00")));
    }

    @Test
    void positiveAmountIncreasesBalanceCycleCreditAndCategoryBalance() {
        PostingResult r = service.process(TestFixtures.daily("0000000000000001", CARD, "25.50", TS), 1L);

        assertThat(r.posted()).isTrue();
        Account a = accounts.findById(1L).orElseThrow();
        assertThat(a.getCurrentBalance()).isEqualByComparingTo("125.50");
        assertThat(a.getCurrentCycleCredit()).isEqualByComparingTo("525.50");
        assertThat(a.getCurrentCycleDebit()).isEqualByComparingTo("-100.00");
        assertThat(balances.findById(new TranCatBalanceId(1L, "01", 1)).orElseThrow().getBalance())
                .isEqualByComparingTo("75.50");
        var posted = transactions.findById("0000000000000001").orElseThrow();
        assertThat(posted.getProcessedTimestamp()).isEqualTo("2024-03-15-10.20.30.450000");
        assertThat(posted.getOriginalTimestamp()).isEqualTo(TS);
    }

    @Test
    void negativeAmountIncreasesCycleDebitAndCreatesMissingCategoryBalance() {
        var daily = TestFixtures.daily("0000000000000002", CARD, "-40.00", TS);
        daily.setTypeCode("02");
        daily.setCategoryCode(3);
        assertThat(service.process(daily, 1L).posted()).isTrue();

        Account a = accounts.findById(1L).orElseThrow();
        assertThat(a.getCurrentBalance()).isEqualByComparingTo("60.00");
        assertThat(a.getCurrentCycleCredit()).isEqualByComparingTo("500.00");
        assertThat(a.getCurrentCycleDebit()).isEqualByComparingTo("-140.00");
        assertThat(balances.findById(new TranCatBalanceId(1L, "02", 3)).orElseThrow().getBalance())
                .isEqualByComparingTo("-40.00");
    }

    @Test
    void unknownCardIsRejectedWithReason100() {
        PostingResult r = service.process(TestFixtures.daily("0000000000000003", "0000000000000000", "1.00", TS), 9L);
        assertThat(r.reasonCode()).isEqualTo(100);
        assertThat(r.reasonDescription()).isEqualTo("INVALID CARD NUMBER FOUND");
        assertThat(rejects.findByJobExecutionIdOrderById(9L)).hasSize(1);
        assertThat(transactions.existsById("0000000000000003")).isFalse();
    }

    @Test
    void cardWithoutAccountIsRejectedWithReason101() {
        PostingResult r = service.process(TestFixtures.daily("0000000000000004", "4999999999999999", "1.00", TS), 9L);
        assertThat(r.reasonCode()).isEqualTo(101);
        assertThat(r.reasonDescription()).isEqualTo("ACCOUNT RECORD NOT FOUND");
    }

    @Test
    void amountBeyondCreditLimitIsRejectedWithReason102AndNothingIsUpdated() {
        // cycle credit 500 - cycle debit (-100) + 400.01 = 1000.01 > limit 1000
        PostingResult r = service.process(TestFixtures.daily("0000000000000005", CARD, "400.01", TS), 9L);
        assertThat(r.reasonCode()).isEqualTo(102);
        assertThat(r.reasonDescription()).isEqualTo("OVERLIMIT TRANSACTION");
        assertThat(accounts.findById(1L).orElseThrow().getCurrentBalance()).isEqualByComparingTo("100.00");
    }

    @Test
    void amountExactlyAtCreditLimitIsPosted() {
        assertThat(service.process(TestFixtures.daily("0000000000000006", CARD, "400.00", TS), 9L).posted()).isTrue();
    }

    @Test
    void transactionAfterAccountExpirationIsRejectedWithReason103() {
        PostingResult r = service.process(
                TestFixtures.daily("0000000000000007", CARD, "1.00", "2026-01-01 00:00:00.000000"), 9L);
        assertThat(r.reasonCode()).isEqualTo(103);
        assertThat(r.reasonDescription()).isEqualTo("TRANSACTION RECEIVED AFTER ACCT EXPIRATION");
    }

    @Test
    void expirationReasonOverridesOverlimitWhenBothFail() {
        PostingResult r = service.process(
                TestFixtures.daily("0000000000000008", CARD, "9999.00", "2026-01-01 00:00:00.000000"), 9L);
        assertThat(r.reasonCode()).isEqualTo(103);
    }

    @Test
    void reprocessingAnAlreadyPostedTransactionIdFailsLikeVsamDuprec() {
        service.process(TestFixtures.daily("0000000000000009", CARD, "1.00", TS), 1L);
        assertThatThrownBy(() -> service.process(TestFixtures.daily("0000000000000009", CARD, "1.00", TS), 2L))
                .isInstanceOf(DataIntegrityViolationException.class);
    }
}
