package com.aws.carddemo.service;

import com.aws.carddemo.domain.Account;
import com.aws.carddemo.domain.DisclosureGroup;
import com.aws.carddemo.domain.DisclosureGroupId;
import com.aws.carddemo.domain.TranCatBalance;
import com.aws.carddemo.domain.Transaction;
import com.aws.carddemo.repository.AccountRepository;
import com.aws.carddemo.repository.CardXrefRepository;
import com.aws.carddemo.repository.DisclosureGroupRepository;
import com.aws.carddemo.repository.TranCatBalanceRepository;
import com.aws.carddemo.repository.TransactionRepository;
import com.aws.carddemo.util.CobolDates;
import com.aws.carddemo.util.CobolText;
import java.math.BigDecimal;
import java.math.RoundingMode;
import java.time.Clock;
import java.util.List;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

/** CBACT04C - monthly interest calculation over TCATBALF, grouped by account. */
@Service
public class InterestCalculationService {

    private static final BigDecimal MONTHS_X_PERCENT = new BigDecimal("1200");

    private final TranCatBalanceRepository tranCatBalances;
    private final AccountRepository accounts;
    private final CardXrefRepository xrefs;
    private final DisclosureGroupRepository disclosureGroups;
    private final TransactionRepository transactions;
    private final Clock clock;

    public InterestCalculationService(TranCatBalanceRepository tranCatBalances, AccountRepository accounts,
                                      CardXrefRepository xrefs, DisclosureGroupRepository disclosureGroups,
                                      TransactionRepository transactions, Clock clock) {
        this.tranCatBalances = tranCatBalances;
        this.accounts = accounts;
        this.xrefs = xrefs;
        this.disclosureGroups = disclosureGroups;
        this.transactions = transactions;
        this.clock = clock;
    }

    public record Summary(int recordsRead, int accountsUpdated, int interestTransactions, BigDecimal totalInterest) {
    }

    /**
     * 1300-COMPUTE-INTEREST: (TRAN-CAT-BAL * DIS-INT-RATE) / 1200, truncated to 2 decimals because
     * WS-MONTHLY-INT is PIC S9(09)V99 and the COMPUTE has no ROUNDED phrase.
     */
    public static BigDecimal monthlyInterest(BigDecimal categoryBalance, BigDecimal annualRate) {
        return categoryBalance.multiply(annualRate).divide(MONTHS_X_PERCENT, 2, RoundingMode.DOWN);
    }

    /** @param parmDate PARM-DATE (YYYY-MM-DD) from the INTCALC JCL, used as the transaction id prefix. */
    @Transactional
    public Summary run(String parmDate) {
        if (!CobolDates.isValidDate(parmDate)) {
            throw new IllegalArgumentException("PARM-DATE must be YYYY-MM-DD: " + parmDate);
        }
        List<TranCatBalance> balances = tranCatBalances.findAllInKeyOrder();
        int suffix = 0;
        int accountsUpdated = 0;
        BigDecimal grandTotal = BigDecimal.ZERO.setScale(2);
        Long currentAcct = null;
        Account account = null;
        String cardNumber = null;
        BigDecimal totalInt = BigDecimal.ZERO.setScale(2);

        for (TranCatBalance bal : balances) {
            Long acctId = bal.getId().getAccountId();
            if (!acctId.equals(currentAcct)) {
                if (account != null) {
                    updateAccount(account, totalInt);
                    accountsUpdated++;
                }
                currentAcct = acctId;
                totalInt = BigDecimal.ZERO.setScale(2);
                account = accounts.findById(acctId).orElse(null);
                cardNumber = xrefs.findFirstByAccount(acctId).map(x -> x.getCardNumber()).orElse(null);
            }
            if (account == null) {
                // 1100-GET-ACCT-DATA: ACCOUNT NOT FOUND is only displayed; the record is skipped.
                continue;
            }
            BigDecimal rate = interestRate(account.getGroupId(), bal.getId().getTypeCode(),
                    bal.getId().getCategoryCode());
            if (rate.signum() != 0) {
                BigDecimal monthly = monthlyInterest(bal.getBalance(), rate);
                totalInt = totalInt.add(monthly);
                grandTotal = grandTotal.add(monthly);
                suffix++;
                transactions.save(interestTransaction(parmDate, suffix, account.getAccountId(), cardNumber, monthly));
            }
            // 1400-COMPUTE-FEES is not implemented in the source program.
        }
        if (account != null) {
            updateAccount(account, totalInt);
            accountsUpdated++;
        }
        return new Summary(balances.size(), accountsUpdated, suffix, grandTotal);
    }

    /** 1200-GET-INTEREST-RATE with 1200-A-GET-DEFAULT-INT-RATE fallback. */
    BigDecimal interestRate(String groupId, String typeCode, Integer categoryCode) {
        String group = groupId == null || groupId.isBlank() ? DisclosureGroup.DEFAULT_GROUP : groupId;
        return disclosureGroups.findById(new DisclosureGroupId(group, typeCode, categoryCode))
                .or(() -> disclosureGroups.findById(
                        new DisclosureGroupId(DisclosureGroup.DEFAULT_GROUP, typeCode, categoryCode)))
                .map(DisclosureGroup::getInterestRate)
                .orElse(BigDecimal.ZERO);
    }

    /** 1050-UPDATE-ACCOUNT. */
    private void updateAccount(Account account, BigDecimal totalInt) {
        account.setCurrentBalance(account.getCurrentBalance().add(totalInt));
        account.setCurrentCycleCredit(BigDecimal.ZERO.setScale(2));
        account.setCurrentCycleDebit(BigDecimal.ZERO.setScale(2));
        accounts.save(account);
    }

    /** 1300-B-WRITE-TX. */
    private Transaction interestTransaction(String parmDate, int suffix, Long acctId, String cardNumber,
                                            BigDecimal amount) {
        Transaction t = new Transaction();
        t.setTransactionId(parmDate + CobolText.zeroPad(suffix, 6));
        t.setTypeCode("01");
        t.setCategoryCode(5);
        t.setSource("System");
        t.setDescription("Int. for a/c " + CobolText.zeroPad(acctId, 11));
        t.setAmount(amount);
        t.setMerchantId(0L);
        t.setMerchantName("");
        t.setMerchantCity("");
        t.setMerchantZip("");
        t.setCardNumber(cardNumber);
        String ts = CobolDates.db2Timestamp(clock);
        t.setOriginalTimestamp(ts);
        t.setProcessedTimestamp(ts);
        return t;
    }
}
