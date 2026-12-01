package com.aws.carddemo.service;

import com.aws.carddemo.domain.Account;
import com.aws.carddemo.domain.CardXref;
import com.aws.carddemo.domain.DailyReject;
import com.aws.carddemo.domain.TranCatBalance;
import com.aws.carddemo.domain.TranCatBalanceId;
import com.aws.carddemo.domain.Transaction;
import com.aws.carddemo.repository.AccountRepository;
import com.aws.carddemo.repository.CardXrefRepository;
import com.aws.carddemo.repository.DailyRejectRepository;
import com.aws.carddemo.repository.TranCatBalanceRepository;
import com.aws.carddemo.repository.TransactionRepository;
import com.aws.carddemo.util.CobolDates;
import java.math.BigDecimal;
import java.time.Clock;
import java.util.Optional;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

/** CBTRN02C business rules: 1500-VALIDATE-TRAN and 2000-POST-TRANSACTION. */
@Service
public class TransactionPostingService {

    public static final int INVALID_CARD = 100;
    public static final int ACCOUNT_NOT_FOUND = 101;
    public static final int OVERLIMIT = 102;
    public static final int ACCOUNT_EXPIRED = 103;

    private final CardXrefRepository xrefs;
    private final AccountRepository accounts;
    private final TranCatBalanceRepository tranCatBalances;
    private final TransactionRepository transactions;
    private final DailyRejectRepository rejects;
    private final Clock clock;

    public TransactionPostingService(CardXrefRepository xrefs, AccountRepository accounts,
                                     TranCatBalanceRepository tranCatBalances, TransactionRepository transactions,
                                     DailyRejectRepository rejects, Clock clock) {
        this.xrefs = xrefs;
        this.accounts = accounts;
        this.tranCatBalances = tranCatBalances;
        this.transactions = transactions;
        this.rejects = rejects;
        this.clock = clock;
    }

    /** Validates one daily transaction and posts it, or records a reject (DALYREJS). */
    @Transactional
    public PostingResult process(Transaction daily, Long jobExecutionId) {
        Optional<CardXref> xref = xrefs.findById(daily.getCardNumber());
        PostingResult result;
        Account account = null;
        if (xref.isEmpty()) {
            result = reject(daily, INVALID_CARD, "INVALID CARD NUMBER FOUND");
        } else {
            account = accounts.findById(xref.get().getAccountId()).orElse(null);
            result = account == null
                    ? reject(daily, ACCOUNT_NOT_FOUND, "ACCOUNT RECORD NOT FOUND")
                    : validateAgainstAccount(daily, account);
        }
        if (result.posted()) {
            post(daily, xref.get(), account);
        } else {
            rejects.save(new DailyReject(jobExecutionId, daily, result.reasonCode(), result.reasonDescription()));
        }
        return result;
    }

    /** 1500-B-LOOKUP-ACCT: credit limit and expiration checks (a later failure overrides an earlier one). */
    PostingResult validateAgainstAccount(Transaction daily, Account account) {
        PostingResult result = new PostingResult(daily.getTransactionId(), 0, null);
        BigDecimal tempBal = account.getCurrentCycleCredit()
                .subtract(account.getCurrentCycleDebit())
                .add(daily.getAmount());
        if (account.getCreditLimit().compareTo(tempBal) < 0) {
            result = reject(daily, OVERLIMIT, "OVERLIMIT TRANSACTION");
        }
        String origDate = daily.getOriginalTimestamp() == null || daily.getOriginalTimestamp().length() < 10
                ? "" : daily.getOriginalTimestamp().substring(0, 10);
        if (account.getExpirationDate() == null || account.getExpirationDate().compareTo(origDate) < 0) {
            result = reject(daily, ACCOUNT_EXPIRED, "TRANSACTION RECEIVED AFTER ACCT EXPIRATION");
        }
        return result;
    }

    private void post(Transaction daily, CardXref xref, Account account) {
        Transaction tran = daily.copy();
        tran.setProcessedTimestamp(CobolDates.db2Timestamp(clock));

        // 2700-UPDATE-TCATBAL (create the record when it does not exist)
        TranCatBalanceId key = new TranCatBalanceId(xref.getAccountId(), daily.getTypeCode(), daily.getCategoryCode());
        TranCatBalance bal = tranCatBalances.findById(key)
                .orElseGet(() -> new TranCatBalance(key, BigDecimal.ZERO.setScale(2)));
        bal.setBalance(bal.getBalance().add(daily.getAmount()));
        tranCatBalances.save(bal);

        // 2800-UPDATE-ACCOUNT-REC
        account.setCurrentBalance(account.getCurrentBalance().add(daily.getAmount()));
        if (daily.getAmount().signum() >= 0) {
            account.setCurrentCycleCredit(account.getCurrentCycleCredit().add(daily.getAmount()));
        } else {
            account.setCurrentCycleDebit(account.getCurrentCycleDebit().add(daily.getAmount()));
        }
        accounts.save(account);

        // 2900-WRITE-TRANSACTION-FILE
        transactions.save(tran);
    }

    private static PostingResult reject(Transaction daily, int code, String desc) {
        return new PostingResult(daily.getTransactionId(), code, desc);
    }
}
