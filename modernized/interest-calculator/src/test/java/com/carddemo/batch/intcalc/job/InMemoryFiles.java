package com.carddemo.batch.intcalc.job;

import com.carddemo.batch.intcalc.domain.Account;
import com.carddemo.batch.intcalc.domain.CardXref;
import com.carddemo.batch.intcalc.domain.DisclosureGroup;
import com.carddemo.batch.intcalc.domain.DisclosureGroupKey;
import com.carddemo.batch.intcalc.domain.TranCatBalance;
import com.carddemo.batch.intcalc.domain.Transaction;
import com.carddemo.batch.intcalc.repository.AccountRepository;
import com.carddemo.batch.intcalc.repository.CardXrefRepository;
import com.carddemo.batch.intcalc.repository.DisclosureGroupRepository;
import com.carddemo.batch.intcalc.repository.FileStatusException;
import com.carddemo.batch.intcalc.repository.TranCatBalanceSource;
import com.carddemo.batch.intcalc.repository.TransactionSink;
import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.Iterator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;

/** In-memory stand-ins for the four VSAM files and the TRANSACT output. */
final class InMemoryFiles {

    final List<TranCatBalance> tranCatBalances = new ArrayList<>();
    final List<CardXref> xrefs = new ArrayList<>();
    final Map<DisclosureGroupKey, DisclosureGroup> groups = new LinkedHashMap<>();
    final Map<Long, Account> accounts = new LinkedHashMap<>();
    final List<Long> rewrites = new ArrayList<>();
    final List<Transaction> transactions = new ArrayList<>();
    final List<DisclosureGroupKey> groupReads = new ArrayList<>();
    String failRewriteWithStatus;

    InMemoryFiles balance(long acctId, String type, int cat, String bal) {
        tranCatBalances.add(new TranCatBalance(acctId, type, cat, new BigDecimal(bal)));
        return this;
    }

    InMemoryFiles account(long acctId, String groupId, String currBal) {
        accounts.put(acctId, new Account(acctId, "Y", new BigDecimal(currBal), new BigDecimal("5000.00"),
                new BigDecimal("1000.00"), "2014-11-20", "2025-05-20", "2025-05-20",
                new BigDecimal("125.50"), new BigDecimal("75.25"), "12345", groupId, ""));
        return this;
    }

    InMemoryFiles xref(String cardNum, long acctId) {
        xrefs.add(new CardXref(cardNum, 1L, acctId));
        return this;
    }

    InMemoryFiles group(String groupId, String type, int cat, String rate) {
        DisclosureGroupKey key = new DisclosureGroupKey(groupId, type, cat);
        groups.put(key, new DisclosureGroup(key, new BigDecimal(rate)));
        return this;
    }

    TranCatBalanceSource tcatbal() {
        Iterator<TranCatBalance> it = tranCatBalances.iterator();
        return new TranCatBalanceSource() {
            @Override
            public Optional<TranCatBalance> next() {
                return it.hasNext() ? Optional.of(it.next()) : Optional.empty();
            }

            @Override
            public void close() {
            }
        };
    }

    CardXrefRepository xrefRepo() {
        return new CardXrefRepository() {
            @Override
            public List<CardXref> findByAccountId(long acctId) {
                return xrefs.stream().filter(x -> x.acctId() == acctId).toList();
            }

            @Override
            public void close() {
            }
        };
    }

    DisclosureGroupRepository groupRepo() {
        return new DisclosureGroupRepository() {
            @Override
            public Optional<DisclosureGroup> findByKey(DisclosureGroupKey key) {
                groupReads.add(key);
                return Optional.ofNullable(groups.get(key));
            }

            @Override
            public void close() {
            }
        };
    }

    AccountRepository accountRepo() {
        return new AccountRepository() {
            @Override
            public Optional<Account> findById(long acctId) {
                return Optional.ofNullable(accounts.get(acctId)).map(Account::new);
            }

            @Override
            public void rewrite(Account account) {
                if (failRewriteWithStatus != null) {
                    throw new FileStatusException(failRewriteWithStatus, "rewrite failed");
                }
                accounts.put(account.getAcctId(), new Account(account));
                rewrites.add(account.getAcctId());
            }

            @Override
            public void close() {
            }
        };
    }

    TransactionSink sink() {
        return new TransactionSink() {
            @Override
            public void write(Transaction transaction) {
                transactions.add(transaction);
            }

            @Override
            public void close() {
            }
        };
    }
}
