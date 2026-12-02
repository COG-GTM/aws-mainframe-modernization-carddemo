package com.carddemo.transaction.domain;

import com.carddemo.common.traceability.CobolSource;
import org.springframework.data.jpa.repository.JpaRepository;

/**
 * TRANCATG by {@code TRAN-CAT-KEY}.
 */
@CobolSource(program = "CBTRN03C", paragraph = "1500-C-LOOKUP-TRANCATG")
public interface TranCategoryRepository extends JpaRepository<TranCategory, TranCategoryId> {
}
