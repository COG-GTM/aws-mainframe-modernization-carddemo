package com.carddemo.account.posting;

import com.carddemo.account.domain.Account;
import com.carddemo.account.domain.AccountRepository;
import com.carddemo.common.cobol.CobolDecimal;
import com.carddemo.common.error.CicsResp;
import com.carddemo.common.error.CicsRespException;
import com.carddemo.common.traceability.CobolSource;
import jakarta.persistence.EntityManager;
import jakarta.persistence.LockModeType;
import java.math.BigDecimal;
import java.util.List;
import java.util.regex.Pattern;
import org.springframework.http.HttpStatus;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

/**
 * CBTRN02C {@code 2800-UPDATE-ACCOUNT-REC}: {@code ADD DALYTRAN-AMT TO ACCT-CURR-BAL}, then to
 * {@code ACCT-CURR-CYC-CREDIT} when the amount is zero or more, else to {@code ACCT-CURR-CYC-DEBIT}, {@code REWRITE}.
 * The ADDs have no {@code ON SIZE ERROR}, so high-order digits of the S9(10)V99 fields are dropped. Applied once per
 * TRAN-ID: the same TRAN-ID, account and amount again returns the stored result, anything else is a conflict.
 */
@Service
@CobolSource(program = "CBTRN02C", paragraph = "2800-UPDATE-ACCOUNT-REC")
public class AccountPostingService {

    private static final String PROGRAM = "CBTRN02C";
    private static final String PARAGRAPH = "2800-UPDATE-ACCOUNT-REC";
    private static final Pattern TRAN_ID = Pattern.compile("[\\x20-\\x7E]{1,16}");

    private final AccountRepository accounts;
    private final AccountPostingRepository postings;
    private final EntityManager entityManager;

    public AccountPostingService(AccountRepository accounts, AccountPostingRepository postings,
                                 EntityManager entityManager) {
        this.accounts = accounts;
        this.postings = postings;
        this.entityManager = entityManager;
    }

    /** The stored posting and whether this call applied it (false: a replay). */
    @CobolSource(program = PROGRAM, paragraph = PARAGRAPH)
    public record Applied(AccountPosting posting, boolean applied) {
    }

    @Transactional
    @CobolSource(program = PROGRAM, paragraph = PARAGRAPH,
            note = "ADD DALYTRAN-AMT TO ACCT-CURR-BAL and ACCT-CURR-CYC-CREDIT / -DEBIT, REWRITE FD-ACCTFILE-REC")
    public Applied post(String tranId, long acctId, BigDecimal amt) {
        if (tranId == null || !TRAN_ID.matcher(tranId).matches()) {
            throw new CicsRespException(CicsResp.VALIDATION, "tranId must be 1-16 printable characters (TRAN-ID X(16))",
                    PROGRAM, PARAGRAPH);
        }
        if (amt == null || amt.scale() > 2 || !CobolDecimal.fits(amt, 9, 2)) {
            throw new CicsRespException(CicsResp.VALIDATION, "amt must fit DALYTRAN-AMT S9(09)V99", PROGRAM,
                    PARAGRAPH);
        }
        Account account = entityManager.find(Account.class, acctId, LockModeType.PESSIMISTIC_WRITE);
        AccountPosting stored = postings.findById(tranId).orElse(null);
        if (stored != null) {
            if (stored.getAcctId() == acctId && stored.getAmt().compareTo(amt) == 0) {
                return new Applied(stored, false);
            }
            throw new CicsRespException(CicsResp.DUPREC, HttpStatus.CONFLICT, "TRAN-ID " + tranId
                    + " was already posted with other content", PROGRAM, PARAGRAPH, List.of());
        }
        if (account == null) {
            throw new CicsRespException(CicsResp.NOTFND, "ACCOUNT NOT FOUND: " + String.format("%011d", acctId),
                    PROGRAM, PARAGRAPH);
        }
        BigDecimal before = account.getCurrBal();
        account.setCurrBal(add(before, amt));
        if (amt.signum() >= 0) {
            account.setCurrCycCredit(add(account.getCurrCycCredit(), amt));
        } else {
            account.setCurrCycDebit(add(account.getCurrCycDebit(), amt));
        }
        accounts.saveAndFlush(account);
        // persist, not merge: a concurrent post of the same TRAN-ID fails on the primary key instead of overwriting
        AccountPosting posting = new AccountPosting(tranId, acctId, amt.setScale(2), before, account.getCurrBal(),
                account.getCurrCycCredit(), account.getCurrCycDebit());
        entityManager.persist(posting);
        entityManager.flush();
        return new Applied(posting, true);
    }

    /** ADD into an S9(10)V99 field with no ON SIZE ERROR. */
    private static BigDecimal add(BigDecimal field, BigDecimal amt) {
        return CobolDecimal.move(field.add(amt), 10, 2, true);
    }
}
