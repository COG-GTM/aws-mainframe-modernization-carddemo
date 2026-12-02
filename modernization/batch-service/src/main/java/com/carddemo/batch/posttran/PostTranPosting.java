package com.carddemo.batch.posttran;

import com.carddemo.common.cobol.CobolDecimal;
import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.traceability.CobolSource;
import java.math.BigDecimal;
import java.time.LocalDateTime;
import java.util.List;
import java.util.Locale;
import java.util.Optional;

/**
 * CBTRN02C's per-record logic against the system of record: {@code 1500-VALIDATE-TRAN} through
 * {@link PostingServices#cardAccount}, then {@code 2000-POST-TRANSACTION} through the idempotent posting APIs. Before
 * validating, a TRAN-ID that is already posted is posted again with its stored account: from the same staged record (a
 * restart) the APIs return the stored result, so nothing moves twice; from another record (repeated in DALYTRAN or
 * posted on an earlier day), or with other content, transaction-service refuses it and the job abends as CBTRN02C's
 * duplicate TRANSACT WRITE does. A valid transaction posts TCATBALF and TRANSACT first (one local transaction in
 * transaction-service), then the account delta, so a failure between the two is completed by the next run's replay.
 */
@CobolSource(program = "CBTRN02C", paragraph = "1000-DALYTRAN-GET-NEXT")
public final class PostTranPosting {

    public static final int DALYTRAN_LENGTH = 350;
    public static final int REJECT_LENGTH = 430;
    public static final int INVALID_CARD = 100;
    public static final int ACCOUNT_NOT_FOUND = 101;
    public static final int OVERLIMIT = 102;
    public static final int AFTER_EXPIRATION = 103;

    /** One staged DALYTRAN-RECORD of {@code batch.dalytran_input}: the raw bytes and the loader's typed columns. */
    @CobolSource(program = "CBTRN02C", paragraph = "1000-DALYTRAN-GET-NEXT")
    public record Staged(long stagingInstance, int recordSeq, byte[] raw, String tranId, String typeCd, Short catCd, String source,
                         String description, BigDecimal amt, Long merchantId, String merchantName,
                         String merchantCity, String merchantZip, String cardNum, String origTs) {
    }

    /** WS-VALIDATION-FAIL-REASON and its description; reason 0 is valid. */
    @CobolSource(program = "CBTRN02C", paragraph = "1500-VALIDATE-TRAN")
    public record Validation(int reason, String description) {
        static final Validation OK = new Validation(0, "");
    }

    /** What happened to one record. */
    @CobolSource(program = "CBTRN02C", paragraph = "1000-DALYTRAN-GET-NEXT")
    public enum Outcome { POSTED, REPLAYED, REJECTED }

    private final PostingServices services;

    public PostTranPosting(PostingServices services) {
        this.services = services;
    }

    /** One iteration of the PERFORM UNTIL END-OF-FILE loop; a reject's Validation is returned for 2500. */
    @CobolSource(program = "CBTRN02C", paragraph = "1000-DALYTRAN-GET-NEXT",
            note = "already posted? replay : 1500-VALIDATE-TRAN, then 2000-POST-TRANSACTION or 2500-WRITE-REJECT-REC")
    public Validation process(Staged s, LocalDateTime now) {
        requireTyped(s);
        Optional<Long> posted = services.postedAccount(s.tranId());
        if (posted.isPresent()) {
            post(s, posted.get(), db2FormatTimestamp(now));
            return null;
        }
        Validation validation = validate(s);
        if (validation.reason() == 0) {
            long acctId = services.cardAccount(s.cardNum()).orElseThrow().acctId();
            post(s, acctId, db2FormatTimestamp(now));
        }
        return validation;
    }

    /**
     * {@code 1500-A-LOOKUP-XREF}, {@code 1500-B-LOOKUP-ACCT}: the over-limit test uses cycle credit - cycle debit +
     * amount (COMPUTE into S9(09)V99, high-order digits dropped), not the current balance; the expiration test runs
     * after it and overwrites reason 102 with 103.
     */
    @CobolSource(program = "CBTRN02C", paragraph = "1500-VALIDATE-TRAN")
    Validation validate(Staged s) {
        Optional<PostingServices.CardAccount> card = services.cardAccount(s.cardNum());
        if (card.isEmpty()) {
            return new Validation(INVALID_CARD, "INVALID CARD NUMBER FOUND");
        }
        PostingServices.CardAccount account = card.get();
        if (!account.accountFound()) {
            return new Validation(ACCOUNT_NOT_FOUND, "ACCOUNT RECORD NOT FOUND");
        }
        Validation validation = Validation.OK;
        BigDecimal tempBal = CobolDecimal.move(
                account.currCycCredit().subtract(account.currCycDebit()).add(s.amt()), 9, 2, true);
        if (account.creditLimit().compareTo(tempBal) < 0) {
            validation = new Validation(OVERLIMIT, "OVERLIMIT TRANSACTION");
        }
        if (account.expirationDate().compareTo(s.origTs().substring(0, 10)) < 0) {
            validation = new Validation(AFTER_EXPIRATION, "TRANSACTION RECEIVED AFTER ACCT EXPIRATION");
        }
        return validation;
    }

    @CobolSource(program = "CBTRN02C", paragraph = "2000-POST-TRANSACTION",
            note = "2700-UPDATE-TCATBAL + 2900-WRITE-TRANSACTION-FILE in transaction-service, then 2800")
    private void post(Staged s, long acctId, String procTs) {
        services.postTransaction(new PostingServices.Posting(s.tranId(), acctId, s.typeCd(), s.catCd(), s.source(),
                s.description(), s.amt(), s.merchantId(), s.merchantName(), s.merchantCity(), s.merchantZip(),
                s.cardNum(), s.origTs(), procTs, s.stagingInstance(), s.recordSeq()));
        services.postAccount(s.tranId(), acctId, s.amt());
    }

    private static void requireTyped(Staged s) {
        if (s.raw() == null || s.raw().length != DALYTRAN_LENGTH || s.tranId() == null || s.typeCd() == null
                || s.catCd() == null || s.amt() == null || s.merchantId() == null || s.cardNum() == null
                || s.origTs() == null || s.origTs().length() < 10) {
            throw new IllegalStateException("staged DALYTRAN record " + s.recordSeq() + " is not a valid record");
        }
    }

    /** REJECT-TRAN-DATA (the DALYTRAN record as read) + VALIDATION-TRAILER: reason 9(04), description X(76). */
    @CobolSource(program = "CBTRN02C", paragraph = "2500-WRITE-REJECT-REC")
    public static byte[] rejectRecord(byte[] raw, int reason, String description, CodePage codePage) {
        byte[] record = new byte[REJECT_LENGTH];
        System.arraycopy(raw, 0, record, 0, DALYTRAN_LENGTH);
        byte[] trailer = String.format(Locale.ROOT, "%04d%-76s", reason, description == null ? "" : description)
                .getBytes(codePage.charset());
        System.arraycopy(trailer, 0, record, DALYTRAN_LENGTH, REJECT_LENGTH - DALYTRAN_LENGTH);
        return record;
    }

    /** {@code yyyy-mm-dd-hh.mm.ss.hh0000}: FUNCTION CURRENT-DATE to hundredths, DB2-REST '0000'. */
    @CobolSource(program = "CBTRN02C", paragraph = "Z-GET-DB2-FORMAT-TIMESTAMP")
    public static String db2FormatTimestamp(LocalDateTime now) {
        return String.format(Locale.ROOT, "%04d-%02d-%02d-%02d.%02d.%02d.%02d0000", now.getYear(),
                now.getMonthValue(), now.getDayOfMonth(), now.getHour(), now.getMinute(), now.getSecond(),
                now.getNano() / 10_000_000);
    }

    /** The closing DISPLAYs. */
    @CobolSource(program = "CBTRN02C", note = "DISPLAY 'TRANSACTIONS PROCESSED :' ... 'TRANSACTIONS REJECTED  :'")
    public static List<String> summary(long processed, long rejected) {
        return List.of(String.format(Locale.ROOT, "TRANSACTIONS PROCESSED :%09d", processed),
                String.format(Locale.ROOT, "TRANSACTIONS REJECTED  :%09d", rejected));
    }
}
