package com.carddemo.account.interest;

import com.carddemo.common.traceability.CobolSource;
import org.springframework.data.jpa.repository.JpaRepository;

/** Applied interest cycles by (account, cycle month). */
@CobolSource(program = "CBACT04C", paragraph = "1050-UPDATE-ACCOUNT")
public interface InterestCycleRepository extends JpaRepository<InterestCycle, InterestCycle.Key> {
}
