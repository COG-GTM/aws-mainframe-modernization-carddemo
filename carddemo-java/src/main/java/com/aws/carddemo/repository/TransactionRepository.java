package com.aws.carddemo.repository;

import com.aws.carddemo.domain.Transaction;
import java.util.List;
import org.springframework.data.domain.Page;
import org.springframework.data.domain.Pageable;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.data.jpa.repository.Query;

public interface TransactionRepository extends JpaRepository<Transaction, String> {

    /** STARTBR/READNEXT on TRANSACT from a given key (COTRN00C). */
    Page<Transaction> findByTransactionIdGreaterThanEqualOrderByTransactionIdAsc(String transactionId, Pageable pageable);

    /**
     * Highest numeric transaction id - replaces STARTBR HIGH-VALUES + READPREV used by COBIL00C/COTRN02C.
     * Interest transactions (CBACT04C) use date-prefixed ids and are excluded.
     */
    @Query("select max(t.transactionId) from Transaction t where t.transactionId not like '%-%'")
    String findMaxNumericTransactionId();

    List<Transaction> findByCardNumberOrderByTransactionId(String cardNumber);

    /** TRANREPT: SORT INCLUDE on TRAN-PROC-TS date range, SORT FIELDS=(TRAN-CARD-NUM). */
    @Query("select t from Transaction t where substring(t.processedTimestamp, 1, 10) between :start and :end "
            + "order by t.cardNumber, t.transactionId")
    List<Transaction> findProcessedBetween(String start, String end);
}
