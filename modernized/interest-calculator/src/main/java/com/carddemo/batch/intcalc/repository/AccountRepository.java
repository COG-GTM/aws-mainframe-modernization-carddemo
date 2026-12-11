package com.carddemo.batch.intcalc.repository;

import com.carddemo.batch.intcalc.domain.Account;
import java.util.Optional;

/** ACCTFILE opened I-O, ACCESS RANDOM, keyed by ACCT-ID. */
public interface AccountRepository extends AutoCloseable {

    /** Empty when the key is not on file (status 23). */
    Optional<Account> findById(long acctId);

    /** REWRITE of an existing record; throws {@link FileStatusException} if it cannot be rewritten. */
    void rewrite(Account account);

    @Override
    void close();
}
