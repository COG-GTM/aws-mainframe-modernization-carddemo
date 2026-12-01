package com.aws.carddemo.repository;

import com.aws.carddemo.domain.TranCatBalance;
import com.aws.carddemo.domain.TranCatBalanceId;
import java.util.List;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.data.jpa.repository.Query;

public interface TranCatBalanceRepository extends JpaRepository<TranCatBalance, TranCatBalanceId> {

    /** Sequential read of TCATBALF in key order (CBACT04C). */
    @Query("select b from TranCatBalance b order by b.id.accountId, b.id.typeCode, b.id.categoryCode")
    List<TranCatBalance> findAllInKeyOrder();
}
