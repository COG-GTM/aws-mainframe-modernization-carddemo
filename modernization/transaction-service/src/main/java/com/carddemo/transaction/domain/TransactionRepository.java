package com.carddemo.transaction.domain;

import com.carddemo.common.traceability.CobolSource;
import org.springframework.data.domain.Limit;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.data.jpa.repository.Query;
import java.util.List;

/**
 * TRANSACT by primary key {@code TRAN-ID}, and the alternate index on {@code TRAN-PROC-TS}. Range bounds compare the
 * verbatim 26-byte {@code proc_ts} text byte-wise ({@code COLLATE "C"}); duplicates come back in
 * {@code (proc_ts, insert_seq)} order (L7, L13).
 */
@CobolSource(program = "COTRN01C", paragraph = "READ-TRANSACT-FILE")
public interface TransactionRepository extends JpaRepository<Transaction, String> {

    /** Transactions whose full {@code TRAN-PROC-TS} lies in {@code [from, to]}, in alternate-index order (TRANIDX). */
    @CobolSource(program = "TRANIDX", note = "TRANSACT alternate index on TRAN-PROC-TS; no program reads through it")
    @Query("select t from Transaction t where t.procTs >= :from and t.procTs <= :to order by t.procTs, t.insertSeq")
    List<Transaction> findAllByProcTsBetween(String from, String to);

    /**
     * TRANREPT input: {@code TRAN-PROC-TS(1:10)} between the report dates (both inclusive, compared as text), sorted by
     * card number like its SORT step so CBTRN03C's card-change totals see each card once; ties keep TRANSACT key order.
     */
    @CobolSource(program = "CBTRN03C", paragraph = "1000-TRANFILE-GET-NEXT")
    @Query("select t from Transaction t where substring(t.procTs, 1, 10) >= :startDate"
            + " and substring(t.procTs, 1, 10) <= :endDate order by t.cardNum, t.tranId")
    List<Transaction> findAllForReport(String startDate, String endDate);

    /** {@code STARTBR} at {@code tranId} (GTEQ) then {@code READNEXT} up to {@code limit} records. */
    @CobolSource(program = "COTRN00C", paragraph = "PROCESS-PAGE-FORWARD")
    List<Transaction> findByTranIdGreaterThanEqualOrderByTranIdAsc(String tranId, Limit limit);

    /** {@code STARTBR} at {@code tranId} then {@code READPREV} up to {@code limit} records, nearest first. */
    @CobolSource(program = "COTRN00C", paragraph = "PROCESS-PAGE-BACKWARD")
    List<Transaction> findByTranIdLessThanOrderByTranIdDesc(String tranId, Limit limit);
}
