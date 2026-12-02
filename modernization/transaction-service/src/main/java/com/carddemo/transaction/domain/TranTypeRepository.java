package com.carddemo.transaction.domain;

import com.carddemo.common.traceability.CobolSource;
import org.springframework.data.jpa.repository.JpaRepository;

/**
 * TRANTYPE by {@code TRAN-TYPE}.
 */
@CobolSource(program = "CBTRN03C", paragraph = "1500-B-LOOKUP-TRANTYPE")
public interface TranTypeRepository extends JpaRepository<TranType, String> {
}
