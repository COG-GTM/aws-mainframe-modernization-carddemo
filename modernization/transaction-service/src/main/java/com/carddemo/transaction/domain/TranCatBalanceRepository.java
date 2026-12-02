package com.carddemo.transaction.domain;

import com.carddemo.common.traceability.CobolSource;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.data.jpa.repository.Query;
import java.util.List;

/**
 * TCATBALF by {@code TRAN-CAT-KEY}.
 */
@CobolSource(program = "CBTRN02C", paragraph = "2700-UPDATE-TCATBAL")
public interface TranCatBalanceRepository extends JpaRepository<TranCatBalance, TranCatBalanceId> {

    /** Sequential read of TCATBALF in key order. */
    @CobolSource(program = "CBACT04C", paragraph = "1000-TCATBALF-GET-NEXT")
    @Query("select b from TranCatBalance b order by b.id.acctId, b.id.typeCd, b.id.catCd")
    List<TranCatBalance> findAllInKeyOrder();
}
