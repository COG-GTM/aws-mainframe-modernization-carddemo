package com.carddemo.transaction.posting;

import com.carddemo.common.cobol.CobolDecimal;
import com.carddemo.common.error.CicsResp;
import com.carddemo.common.error.CicsRespException;
import com.carddemo.common.traceability.CobolSource;
import com.carddemo.transaction.domain.TranCatBalance;
import com.carddemo.transaction.domain.TranCatBalanceId;
import com.carddemo.transaction.domain.TranCatBalanceRepository;
import com.carddemo.transaction.domain.Transaction;
import com.carddemo.transaction.domain.TransactionRepository;
import jakarta.persistence.EntityManager;
import jakarta.persistence.LockModeType;
import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.time.LocalDateTime;
import java.time.format.DateTimeFormatter;
import java.time.format.DateTimeParseException;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import org.springframework.http.HttpStatus;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;
import tools.jackson.databind.json.JsonMapper;

/**
 * CBTRN02C {@code 2700-UPDATE-TCATBAL} and {@code 2900-WRITE-TRANSACTION-FILE} for one valid daily transaction, with
 * the TransactionPosted outbox row, in one local transaction. {@code ADD DALYTRAN-AMT TO TRAN-CAT-BAL} has no
 * {@code ON SIZE ERROR}, so high-order digits of the S9(09)V99 balance are dropped; a missing TCATBALF key is created
 * at zero first ({@code 2700-A-CREATE-TCATBAL-REC}). Idempotent by TRAN-ID: the same content again returns the stored
 * result, other content (or a TRAN-ID already in TRANSACT without a posting) is a conflict, as CBTRN02C's WRITE of a
 * duplicate key fails. The content is every DALYTRAN field and the account; TRAN-PROC-TS is the time of the first
 * posting and is kept by a replay.
 */
@Service
@CobolSource(program = "CBTRN02C", paragraph = "2000-POST-TRANSACTION")
public class TransactionPostingService {

    private static final String PROGRAM = "CBTRN02C";
    private static final DateTimeFormatter TS = DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH:mm:ss.SSSSSS");

    private final TranCatBalanceRepository balances;
    private final TransactionRepository transactions;
    private final PostingOutboxRepository outbox;
    private final EntityManager entityManager;
    private final JsonMapper json = JsonMapper.builder().build();

    public TransactionPostingService(TranCatBalanceRepository balances, TransactionRepository transactions,
                                     PostingOutboxRepository outbox, EntityManager entityManager) {
        this.balances = balances;
        this.transactions = transactions;
        this.outbox = outbox;
        this.entityManager = entityManager;
    }

    /**
     * A posting request: XREF-ACCT-ID and the DALYTRAN-RECORD fields CBTRN02C moves to TRAN-RECORD, plus the staged
     * DALYTRAN record it came from (staging job instance, record_seq).
     */
    @CobolSource(program = PROGRAM, paragraph = "2000-POST-TRANSACTION", note = "MOVE DALYTRAN-* TO TRAN-*")
    public record Posting(String tranId, long acctId, String typeCd, short catCd, String source, String description,
                          BigDecimal amt, long merchantId, String merchantName, String merchantCity,
                          String merchantZip, String cardNum, String origTs, String procTs, long sourceInstance,
                          int sourceRecordSeq) {
    }

    /** The stored posting and whether this call applied it (false: a replay). */
    @CobolSource(program = PROGRAM, paragraph = "2000-POST-TRANSACTION")
    public record Applied(PostingOutbox posting, boolean applied) {
    }

    @Transactional(readOnly = true)
    @CobolSource(program = PROGRAM, paragraph = "2000-POST-TRANSACTION", note = "already posted: the stored result")
    public Optional<PostingOutbox> find(String tranId) {
        return outbox.findById(tranId);
    }

    @Transactional
    @CobolSource(program = PROGRAM, paragraph = "2000-POST-TRANSACTION",
            note = "2700-UPDATE-TCATBAL, then 2900-WRITE-TRANSACTION-FILE, plus the outbox row")
    public Applied post(Posting p) {
        validate(p);
        String digest = digest(p);
        PostingOutbox stored = outbox.findById(p.tranId()).orElse(null);
        if (stored != null) {
            if (!stored.getContentSha256().equals(digest)) {
                throw conflict("TRAN-ID " + p.tranId() + " was already posted with other content");
            }
            // a replay is the same DALYTRAN record again (a restart); another record is a duplicate WRITE
            if (!Objects.equals(stored.getSourceJobInstanceId(), p.sourceInstance())
                    || !Objects.equals(stored.getSourceRecordSeq(), p.sourceRecordSeq())) {
                throw conflict("ERROR WRITING TO TRANSACTION FILE: TRAN-ID " + p.tranId()
                        + " was already posted from another DALYTRAN record (status 22)");
            }
            return new Applied(stored, false);
        }
        if (transactions.existsById(p.tranId())) {
            throw conflict("ERROR WRITING TO TRANSACTION FILE: TRAN-ID " + p.tranId() + " exists (status 22)");
        }
        TranCatBalanceId key = new TranCatBalanceId(p.acctId(), p.typeCd(), p.catCd());
        TranCatBalance balance = entityManager.find(TranCatBalance.class, key, LockModeType.PESSIMISTIC_WRITE);
        boolean created = balance == null;
        if (created) {
            // 2700-A-CREATE-TCATBAL-REC: INITIALIZE TRAN-CAT-BAL-RECORD
            balance = new TranCatBalance(key);
            balance.setBalance(BigDecimal.ZERO.setScale(2));
        }
        BigDecimal before = balance.getBalance();
        balance.setBalance(CobolDecimal.move(before.add(p.amt()), 9, 2, true));
        balances.saveAndFlush(balance);
        transactions.saveAndFlush(transaction(p));
        PostingOutbox row = outbox.saveAndFlush(new PostingOutbox(p.tranId(), p.acctId(), p.typeCd(), p.catCd(),
                p.amt().setScale(2), digest, created, before, balance.getBalance(), payload(p, created, before,
                balance.getBalance()), p.sourceInstance(), p.sourceRecordSeq()));
        return new Applied(row, true);
    }

    @CobolSource(program = PROGRAM, paragraph = "2900-WRITE-TRANSACTION-FILE")
    private static Transaction transaction(Posting p) {
        Transaction t = new Transaction(p.tranId());
        t.setTypeCd(p.typeCd());
        t.setCatCd(p.catCd());
        t.setSource(p.source());
        t.setDescription(p.description());
        t.setAmt(p.amt().setScale(2));
        t.setMerchantId(p.merchantId());
        t.setMerchantName(p.merchantName());
        t.setMerchantCity(p.merchantCity());
        t.setMerchantZip(p.merchantZip());
        t.setCardNum(p.cardNum());
        t.setOrigTs(p.origTs());
        t.setProcTs(p.procTs());
        t.setOrigAt(parse(p.origTs()));
        t.setProcAt(parse(p.procTs()));
        return t;
    }

    private static void validate(Posting p) {
        String error = null;
        if (p.tranId() == null || !p.tranId().matches("[\\x20-\\x7E]{1,16}")) {
            error = "tranId must be 1-16 printable characters (TRAN-ID X(16))";
        } else if (p.typeCd() == null || p.typeCd().length() > 2) {
            error = "typeCd must be at most 2 characters";
        } else if (p.catCd() < 0 || p.catCd() > 9999) {
            error = "catCd must fit 9(04)";
        } else if (p.amt() == null || p.amt().scale() > 2 || !CobolDecimal.fits(p.amt(), 9, 2)) {
            error = "amt must fit DALYTRAN-AMT S9(09)V99";
        } else if (p.sourceInstance() <= 0 || p.sourceRecordSeq() <= 0) {
            error = "sourceInstance and sourceRecordSeq must name the staged DALYTRAN record";
        } else if (p.merchantId() < 0 || p.merchantId() > 999_999_999L) {
            error = "merchantId must fit 9(09)";
        } else if (p.origTs() == null || p.origTs().length() != 26 || p.procTs() == null
                || p.procTs().length() != 26) {
            error = "origTs and procTs must be 26 characters";
        } else if (!fits(p.source(), 10) || !fits(p.description(), 100) || !fits(p.merchantName(), 50)
                || !fits(p.merchantCity(), 50) || !fits(p.merchantZip(), 10) || !fits(p.cardNum(), 16)) {
            error = "a text field is longer than its picture";
        }
        if (error != null) {
            throw new CicsRespException(CicsResp.VALIDATION, error, PROGRAM, "2000-POST-TRANSACTION");
        }
    }

    private static boolean fits(String text, int length) {
        return text == null || text.length() <= length;
    }

    /** SHA-256 of the posting's content: every field except TRAN-PROC-TS. */
    static String digest(Posting p) {
        String content = String.join("\u0000", p.tranId(), Long.toString(p.acctId()), p.typeCd(),
                Short.toString(p.catCd()), Objects.toString(p.source(), ""), Objects.toString(p.description(), ""),
                p.amt().setScale(2).toPlainString(), Long.toString(p.merchantId()),
                Objects.toString(p.merchantName(), ""), Objects.toString(p.merchantCity(), ""),
                Objects.toString(p.merchantZip(), ""), Objects.toString(p.cardNum(), ""), p.origTs());
        try {
            return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256")
                    .digest(content.getBytes(StandardCharsets.UTF_8)));
        } catch (NoSuchAlgorithmException e) {
            throw new IllegalStateException(e);
        }
    }

    private String payload(Posting p, boolean created, BigDecimal before, BigDecimal after) {
        Map<String, Object> event = new LinkedHashMap<>();
        event.put("tranId", p.tranId());
        event.put("acctId", String.format("%011d", p.acctId()));
        event.put("typeCd", p.typeCd());
        event.put("catCd", p.catCd());
        event.put("amt", p.amt().setScale(2));
        // last four only: event readers do not get the PAN that TRANSACT holds
        event.put("cardLast4", p.cardNum() == null || p.cardNum().length() < 4 ? null
                : p.cardNum().substring(p.cardNum().length() - 4));
        event.put("origTs", p.origTs());
        event.put("procTs", p.procTs());
        event.put("tcatbalCreated", created);
        event.put("tcatbalBefore", before);
        event.put("tcatbalAfter", after);
        return json.writeValueAsString(event);
    }

    private static CicsRespException conflict(String message) {
        return new CicsRespException(CicsResp.DUPREC, HttpStatus.CONFLICT, message, PROGRAM,
                "2900-WRITE-TRANSACTION-FILE", List.of());
    }

    /** {@code yyyy-mm-dd-hh.mm.ss.nnnnnn} or {@code yyyy-mm-dd hh:mm:ss.nnnnnn} for display; null otherwise. */
    private static LocalDateTime parse(String ts) {
        if (ts == null || ts.length() != 26) {
            return null;
        }
        String iso = ts.substring(0, 10) + "T" + ts.substring(11, 13) + ":" + ts.substring(14, 16) + ":"
                + ts.substring(17);
        try {
            return LocalDateTime.parse(iso, TS);
        } catch (DateTimeParseException e) {
            return null;
        }
    }
}
