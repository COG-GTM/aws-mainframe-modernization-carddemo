package com.aws.carddemo.service;

import com.aws.carddemo.domain.Account;
import com.aws.carddemo.domain.CardXref;
import com.aws.carddemo.domain.Transaction;
import com.aws.carddemo.dto.BillPaymentRequest;
import com.aws.carddemo.dto.BillPaymentResponse;
import com.aws.carddemo.exception.CardDemoException;
import com.aws.carddemo.repository.AccountRepository;
import com.aws.carddemo.repository.CardXrefRepository;
import com.aws.carddemo.repository.TransactionRepository;
import com.aws.carddemo.util.CobolDates;
import com.aws.carddemo.util.CobolText;
import java.math.BigDecimal;
import java.time.Clock;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

/** COBIL00C - pay the full current balance of an account. */
@Service
public class BillPaymentService {

    public static final String PAYMENT_TYPE_CD = "02";
    public static final int PAYMENT_CAT_CD = 2;

    private final AccountRepository accounts;
    private final CardXrefRepository xrefs;
    private final TransactionRepository transactions;
    private final TransactionIdGenerator idGenerator;
    private final Clock clock;

    public BillPaymentService(AccountRepository accounts, CardXrefRepository xrefs,
                              TransactionRepository transactions, TransactionIdGenerator idGenerator, Clock clock) {
        this.accounts = accounts;
        this.xrefs = xrefs;
        this.transactions = transactions;
        this.idGenerator = idGenerator;
        this.clock = clock;
    }

    @Transactional
    public BillPaymentResponse pay(BillPaymentRequest request) {
        String acctIn = request.accountId() == null ? "" : request.accountId().trim();
        if (CobolText.isBlank(acctIn)) {
            throw CardDemoException.invalid("Acct ID can NOT be empty...");
        }
        if (!CobolText.isNumeric(acctIn) || acctIn.length() > 11) {
            throw CardDemoException.notFound("Account ID NOT found...");
        }
        String confirm = request.confirm() == null ? "" : request.confirm().trim().toUpperCase();
        if (!confirm.isEmpty() && !"Y".equals(confirm) && !"N".equals(confirm)) {
            throw CardDemoException.invalid("Invalid value. Valid values are (Y/N)...");
        }
        Account account = accounts.findForUpdate(Long.parseLong(acctIn))
                .orElseThrow(() -> CardDemoException.notFound("Account ID NOT found..."));
        if (account.getCurrentBalance().signum() <= 0) {
            throw CardDemoException.invalid("You have nothing to pay...");
        }
        if (!"Y".equals(confirm)) {
            // N or blank: re-display the balance and ask for confirmation (no update).
            return new BillPaymentResponse(account.getAccountId(), account.getCurrentBalance(), null, null,
                    "Confirm to make a bill payment...");
        }

        CardXref xref = xrefs.findFirstByAccount(account.getAccountId())
                .orElseThrow(() -> CardDemoException.notFound("Account ID NOT found..."));
        Transaction t = new Transaction();
        t.setTransactionId(idGenerator.next());
        t.setTypeCode(PAYMENT_TYPE_CD);
        t.setCategoryCode(PAYMENT_CAT_CD);
        t.setSource("POS TERM");
        t.setDescription("BILL PAYMENT - ONLINE");
        t.setAmount(account.getCurrentBalance());
        t.setCardNumber(xref.getCardNumber());
        t.setMerchantId(999999999L);
        t.setMerchantName("BILL PAYMENT");
        t.setMerchantCity("N/A");
        t.setMerchantZip("N/A");
        String ts = CobolDates.onlineTimestamp(clock);
        t.setOriginalTimestamp(ts);
        t.setProcessedTimestamp(ts);
        transactions.save(t);

        BigDecimal paid = t.getAmount();
        account.setCurrentBalance(account.getCurrentBalance().subtract(paid));
        accounts.save(account);
        return new BillPaymentResponse(account.getAccountId(), account.getCurrentBalance(), t.getTransactionId(),
                paid, "Payment successful.  Your Transaction ID is " + t.getTransactionId() + ".");
    }
}
