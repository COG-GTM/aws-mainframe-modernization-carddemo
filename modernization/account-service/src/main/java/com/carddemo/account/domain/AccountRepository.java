package com.carddemo.account.domain;

import com.carddemo.common.traceability.CobolSource;
import org.springframework.data.jpa.repository.JpaRepository;

/**
 * ACCTDATA by primary key {@code ACCT-ID}.
 */
@CobolSource(program = "COACTVWC", paragraph = "9300-GETACCTDATA-BYACCT")
public interface AccountRepository extends JpaRepository<Account, Long> {
}
