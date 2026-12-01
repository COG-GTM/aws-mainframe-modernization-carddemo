package com.aws.carddemo.service;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import com.aws.carddemo.FixedClockConfig;
import com.aws.carddemo.TestFixtures;
import com.aws.carddemo.domain.CardXref;
import com.aws.carddemo.domain.Transaction;
import com.aws.carddemo.dto.BillPaymentRequest;
import com.aws.carddemo.exception.CardDemoException;
import com.aws.carddemo.repository.AccountRepository;
import com.aws.carddemo.repository.CardXrefRepository;
import com.aws.carddemo.repository.TransactionRepository;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.context.annotation.Import;
import org.springframework.http.HttpStatus;
import org.springframework.transaction.annotation.Transactional;

@SpringBootTest(properties = {"carddemo.seed.enabled=false",
        "spring.datasource.url=jdbc:h2:mem:billpay;DB_CLOSE_DELAY=-1;MODE=PostgreSQL"})
@Import(FixedClockConfig.class)
@Transactional
class BillPaymentServiceTest {

    @Autowired BillPaymentService service;
    @Autowired AccountRepository accounts;
    @Autowired CardXrefRepository xrefs;
    @Autowired TransactionRepository transactions;

    @BeforeEach
    void setUp() {
        accounts.save(TestFixtures.account(7, "1234.56", "5000.00", "2030-01-01"));
        accounts.save(TestFixtures.account(8, "0.00", "5000.00", "2030-01-01"));
        accounts.save(TestFixtures.account(9, "-10.00", "5000.00", "2030-01-01"));
        xrefs.save(new CardXref("4000000000000007", 70L, 7L));
        Transaction existing = TestFixtures.daily("0000000000000041", "4000000000000007", "1.00", "2024-01-01");
        transactions.save(existing);
        // interest ids are date-prefixed and must not drive the next online id
        transactions.save(TestFixtures.daily("2024-02-29000001", "4000000000000007", "1.00", "2024-01-01"));
    }

    @Test
    void confirmedPaymentPaysFullBalanceAndZeroesAccount() {
        var r = service.pay(new BillPaymentRequest("00000000007", "Y"));

        assertThat(r.amountPaid()).isEqualByComparingTo("1234.56");
        assertThat(r.currentBalance()).isEqualByComparingTo("0.00");
        assertThat(r.transactionId()).isEqualTo("0000000000000042");
        assertThat(r.message()).isEqualTo("Payment successful.  Your Transaction ID is 0000000000000042.");
        assertThat(accounts.findById(7L).orElseThrow().getCurrentBalance()).isEqualByComparingTo("0.00");
    }

    @Test
    void paymentTransactionHasTypeZeroTwoCategoryTwoAndBillPaymentMerchant() {
        service.pay(new BillPaymentRequest("7", "y"));
        Transaction t = transactions.findById("0000000000000042").orElseThrow();
        assertThat(t.getTypeCode()).isEqualTo("02");
        assertThat(t.getCategoryCode()).isEqualTo(2);
        assertThat(t.getSource()).isEqualTo("POS TERM");
        assertThat(t.getDescription()).isEqualTo("BILL PAYMENT - ONLINE");
        assertThat(t.getAmount()).isEqualByComparingTo("1234.56");
        assertThat(t.getCardNumber()).isEqualTo("4000000000000007");
        assertThat(t.getMerchantId()).isEqualTo(999999999L);
        assertThat(t.getMerchantName()).isEqualTo("BILL PAYMENT");
        assertThat(t.getMerchantCity()).isEqualTo("N/A");
        assertThat(t.getMerchantZip()).isEqualTo("N/A");
        assertThat(t.getOriginalTimestamp()).isEqualTo("2024-03-15 10:20:30.450000");
    }

    @Test
    void unconfirmedPaymentOnlyShowsBalanceAndAsksForConfirmation() {
        var r = service.pay(new BillPaymentRequest("00000000007", ""));
        assertThat(r.message()).isEqualTo("Confirm to make a bill payment...");
        assertThat(r.currentBalance()).isEqualByComparingTo("1234.56");
        assertThat(r.transactionId()).isNull();
        assertThat(service.pay(new BillPaymentRequest("00000000007", "N")).transactionId()).isNull();
        assertThat(accounts.findById(7L).orElseThrow().getCurrentBalance()).isEqualByComparingTo("1234.56");
    }

    @Test
    void zeroOrNegativeBalanceHasNothingToPay() {
        assertThatThrownBy(() -> service.pay(new BillPaymentRequest("00000000008", "Y")))
                .hasMessage("You have nothing to pay...");
        assertThatThrownBy(() -> service.pay(new BillPaymentRequest("00000000009", "Y")))
                .hasMessage("You have nothing to pay...");
    }

    @Test
    void missingUnknownAccountAndInvalidConfirmAreRejected() {
        assertThatThrownBy(() -> service.pay(new BillPaymentRequest(" ", "Y")))
                .hasMessage("Acct ID can NOT be empty...");
        assertThatThrownBy(() -> service.pay(new BillPaymentRequest("00000000099", "Y")))
                .isInstanceOf(CardDemoException.class).hasMessage("Account ID NOT found...")
                .extracting(e -> ((CardDemoException) e).getStatus()).isEqualTo(HttpStatus.NOT_FOUND);
        assertThatThrownBy(() -> service.pay(new BillPaymentRequest("00000000007", "X")))
                .hasMessage("Invalid value. Valid values are (Y/N)...");
    }
}
