package com.carddemo.account;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import com.carddemo.account.domain.Account;
import com.carddemo.account.domain.AccountRepository;
import com.carddemo.account.domain.CardXref;
import com.carddemo.account.domain.CardXrefRepository;
import com.carddemo.account.domain.Customer;
import com.carddemo.account.domain.CustomerRepository;
import com.carddemo.common.testsupport.CarddemoPostgres;
import java.math.BigDecimal;
import java.time.LocalDate;
import java.util.List;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.dao.DataIntegrityViolationException;
import org.springframework.dao.OptimisticLockingFailureException;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;

/**
 * s3.2: account-schema entities against the Flyway-built tables (ddl-auto=validate), the CXACAIX finders and the
 * optimistic locks on ACCTDATA and CUSTDATA.
 */
@SpringBootTest(webEnvironment = SpringBootTest.WebEnvironment.NONE)
class AccountRepositoriesIT {

    @DynamicPropertySource
    static void database(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "account");
    }

    @Autowired
    JdbcTemplate jdbc;

    @Autowired
    AccountRepository accounts;

    @Autowired
    CustomerRepository customers;

    @Autowired
    CardXrefRepository xrefs;

    @BeforeEach
    void clear() {
        jdbc.execute("TRUNCATE accounts, customers, card_xref RESTART IDENTITY");
    }

    @Test
    void cxacaixFindersReturnDuplicatesInInsertionOrder() {
        xrefs.save(xref("9999999999999999", 1L));
        xrefs.save(xref("1111111111111111", 2L));
        xrefs.save(xref("0000000000000001", 1L));
        xrefs.save(xref("5555555555555555", 1L));

        assertThat(xrefs.findAllByAcctId(1L)).extracting(CardXref::getCardNum)
                .containsExactly("9999999999999999", "0000000000000001", "5555555555555555");
        assertThat(xrefs.findAllByAcctId(2L)).extracting(CardXref::getCardNum).containsExactly("1111111111111111");
        assertThat(xrefs.findAllByAcctId(3L)).isEmpty();
        assertThat(xrefs.findFirstByAcctIdOrderByInsertSeqAsc(1L)).get()
                .extracting(CardXref::getCardNum).isEqualTo("9999999999999999");
        assertThat(xrefs.findFirstByAcctIdOrderByInsertSeqAsc(3L)).isEmpty();
        assertThat(xrefs.findById("0000000000000001")).get().extracting(CardXref::getCustId).isEqualTo(100L);
        assertThatThrownBy(() -> xrefs.save(xref("0000000000000001", 2L)))
                .isInstanceOf(DataIntegrityViolationException.class);
    }

    @Test
    void accountRoundTripsMoneyAndDatesAndRejectsStaleRewrite() {
        Account a = account(11L);
        a.setCurrBal(new BigDecimal("-9999999999.99"));
        a.setOpenDate(LocalDate.of(2014, 11, 20));
        accounts.save(a);

        Account first = accounts.findById(11L).orElseThrow();
        Account second = accounts.findById(11L).orElseThrow();
        assertThat(first.getCurrBal()).isEqualByComparingTo("-9999999999.99");
        first.setCreditLimit(new BigDecimal("5000.009"));
        assertThat(first.getCreditLimit()).isEqualTo(new BigDecimal("5000.00"));
        assertThat(first.getOpenDate()).isEqualTo(LocalDate.of(2014, 11, 20));
        assertThat(first.getVersion()).isZero();

        first.setActiveStatus("N");
        assertThat(accounts.save(first).getVersion()).isEqualTo(1L);
        second.setActiveStatus("Y");
        assertThatThrownBy(() -> accounts.save(second)).isInstanceOf(OptimisticLockingFailureException.class);
    }

    @Test
    void customerRewriteIsGuardedByVersion() {
        Customer c = new Customer(100L);
        c.setSsn(123456789L);
        c.setFicoCreditScore((short) 750);
        customers.save(c);

        Customer first = customers.findById(100L).orElseThrow();
        Customer second = customers.findById(100L).orElseThrow();
        first.setFicoCreditScore((short) 760);
        assertThat(customers.save(first).getVersion()).isEqualTo(1L);
        second.setFicoCreditScore((short) 700);
        assertThatThrownBy(() -> customers.save(second)).isInstanceOf(OptimisticLockingFailureException.class);
        assertThat(customers.findById(100L).orElseThrow().getFicoCreditScore()).isEqualTo((short) 760);
    }

    private static CardXref xref(String cardNum, long acctId) {
        CardXref x = new CardXref(cardNum);
        x.setCustId(100L);
        x.setAcctId(acctId);
        return x;
    }

    private static Account account(long id) {
        Account a = new Account(id);
        for (var setter : List.<java.util.function.Consumer<BigDecimal>>of(a::setCurrBal, a::setCreditLimit,
                a::setCashCreditLimit, a::setCurrCycCredit, a::setCurrCycDebit)) {
            setter.accept(BigDecimal.ZERO);
        }
        a.setActiveStatus("Y");
        return a;
    }
}
