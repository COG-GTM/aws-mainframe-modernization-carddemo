package com.carddemo.batch.posttran;

import com.carddemo.common.traceability.CobolSource;
import java.math.BigDecimal;
import java.util.Optional;

/**
 * The system-of-record calls of POSTTRAN (architecture.md §5 C2): batch-service never writes the account or
 * transaction schema (ADR-0004), so CBTRN02C's reads and REWRITE/WRITEs go to account-service and transaction-service.
 */
@CobolSource(program = "CBTRN02C", paragraph = "2000-POST-TRANSACTION")
public interface PostingServices {

    /** XREF-ACCT-ID and the ACCOUNT-RECORD fields of 1500-B-LOOKUP-ACCT; {@code accountFound=false} is reject 101. */
    @CobolSource(program = "CBTRN02C", paragraph = "1500-B-LOOKUP-ACCT")
    record CardAccount(long acctId, boolean accountFound, BigDecimal creditLimit, BigDecimal currCycCredit,
                       BigDecimal currCycDebit, String expirationDate) {
    }

    /**
     * TRAN-RECORD as 2000-POST-TRANSACTION moves it from DALYTRAN-RECORD, with XREF-ACCT-ID and the staged record it
     * came from: only that same record (a restart) replays the posting.
     */
    @CobolSource(program = "CBTRN02C", paragraph = "2000-POST-TRANSACTION")
    record Posting(String tranId, long acctId, String typeCd, short catCd, String source, String description,
                   BigDecimal amt, long merchantId, String merchantName, String merchantCity, String merchantZip,
                   String cardNum, String origTs, String procTs, long sourceInstance, int sourceRecordSeq) {
    }

    /** 1500-A-LOOKUP-XREF: empty is INVALID KEY (reject 100). */
    @CobolSource(program = "CBTRN02C", paragraph = "1500-A-LOOKUP-XREF")
    Optional<CardAccount> cardAccount(String cardNum);

    /** The account of the TRAN-ID's stored posting, when it is already posted. */
    @CobolSource(program = "CBTRN02C", paragraph = "2000-POST-TRANSACTION", note = "already posted?")
    Optional<Long> postedAccount(String tranId);

    /** 2700-UPDATE-TCATBAL + 2900-WRITE-TRANSACTION-FILE (+ outbox); idempotent, conflicting content abends. */
    @CobolSource(program = "CBTRN02C", paragraph = "2900-WRITE-TRANSACTION-FILE")
    void postTransaction(Posting posting);

    /** 2800-UPDATE-ACCOUNT-REC; idempotent by TRAN-ID. */
    @CobolSource(program = "CBTRN02C", paragraph = "2800-UPDATE-ACCOUNT-REC")
    void postAccount(String tranId, long acctId, BigDecimal amt);
}
