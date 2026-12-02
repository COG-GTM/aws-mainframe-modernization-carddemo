package com.carddemo.account.domain;

import com.carddemo.common.traceability.CobolSource;
import org.springframework.data.jpa.repository.JpaRepository;

/**
 * CUSTDATA by primary key {@code CUST-ID}.
 */
@CobolSource(program = "COACTVWC", paragraph = "9400-GETCUSTDATA-BYCUST")
public interface CustomerRepository extends JpaRepository<Customer, Long> {
}
