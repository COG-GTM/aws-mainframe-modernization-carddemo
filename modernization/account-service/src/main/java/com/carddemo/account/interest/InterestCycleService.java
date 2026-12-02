package com.carddemo.account.interest;

import com.carddemo.account.domain.Account;
import com.carddemo.account.domain.AccountRepository;
import com.carddemo.common.cobol.CobolDecimal;
import com.carddemo.common.error.CicsResp;
import com.carddemo.common.error.CicsRespException;
import com.carddemo.common.traceability.CobolSource;
import jakarta.persistence.LockModeType;
import java.math.BigDecimal;
import java.util.List;
import java.util.regex.Pattern;
import org.springframework.http.HttpStatus;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

/**
 * CBACT04C {@code 1050-UPDATE-ACCOUNT}: {@code ADD WS-TOTAL-INT TO ACCT-CURR-BAL}, cycle credit and debit set to 0,
 * {@code REWRITE}. Applied at most once per (account, cycle month = PARM-DATE {@code yyyyMM}): the same PARM-DATE again
 * returns the stored result unchanged, another PARM-DATE of that month is a conflict (L15, L22).
 */
@Service
@CobolSource(program = "CBACT04C", paragraph = "1050-UPDATE-ACCOUNT")
public class InterestCycleService {

    private static final Pattern PARM_DATE = Pattern.compile("[0-9]{4}(0[1-9]|1[0-2])[0-9 ]{0,4}");

    private final AccountRepository accounts;
    private final InterestCycleRepository cycles;
    private final jakarta.persistence.EntityManager entityManager;

    public InterestCycleService(AccountRepository accounts, InterestCycleRepository cycles,
                                jakarta.persistence.EntityManager entityManager) {
        this.accounts = accounts;
        this.cycles = cycles;
        this.entityManager = entityManager;
    }

    /** The outcome of one request: the stored cycle and whether this call applied it (false: a replay). */
    @CobolSource(program = "CBACT04C", paragraph = "1050-UPDATE-ACCOUNT")
    public record Applied(InterestCycle cycle, boolean applied) {
    }

    @Transactional
    @CobolSource(program = "CBACT04C", paragraph = "1050-UPDATE-ACCOUNT",
            note = "ADD WS-TOTAL-INT TO ACCT-CURR-BAL, MOVE 0 TO ACCT-CURR-CYC-CREDIT/DEBIT, REWRITE FD-ACCTFILE-REC")
    public Applied apply(long acctId, String parmDate, BigDecimal totalInterest) {
        if (parmDate == null || !PARM_DATE.matcher(parmDate).matches()) {
            throw new CicsRespException(CicsResp.VALIDATION, "parmDate must start with yyyyMM (JCL PARM-DATE)",
                    "CBACT04C", "1050-UPDATE-ACCOUNT");
        }
        if (totalInterest == null || totalInterest.scale() > 2
                || totalInterest.precision() - totalInterest.scale() > 9
                || !CobolDecimal.fits(totalInterest, 9, 2)) {
            throw new CicsRespException(CicsResp.VALIDATION, "totalInterest must fit WS-TOTAL-INT S9(09)V99",
                    "CBACT04C", "1050-UPDATE-ACCOUNT");
        }
        Account account = entityManager.find(Account.class, acctId, LockModeType.PESSIMISTIC_WRITE);
        if (account == null) {
            throw new CicsRespException(CicsResp.NOTFND, "ACCOUNT NOT FOUND: " + String.format("%011d", acctId),
                    "CBACT04C", "1100-GET-ACCT-DATA");
        }
        String month = parmDate.substring(0, 6);
        InterestCycle stored = cycles.findById(new InterestCycle.Key(acctId, month)).orElse(null);
        if (stored != null) {
            if (stored.getParmDate().equals(parmDate)
                    && stored.getTotalInterest().compareTo(totalInterest) == 0) {
                return new Applied(stored, false);
            }
            throw new CicsRespException(CicsResp.DUPREC, HttpStatus.CONFLICT, "interest for account "
                    + String.format("%011d", acctId) + " cycle " + month + " was already applied with PARM-DATE "
                    + stored.getParmDate(), "CBACT04C", "1050-UPDATE-ACCOUNT", List.of());
        }
        BigDecimal before = account.getCurrBal();
        account.setCurrBal(before.add(totalInterest));
        account.setCurrCycCredit(BigDecimal.ZERO.setScale(2));
        account.setCurrCycDebit(BigDecimal.ZERO.setScale(2));
        accounts.saveAndFlush(account);
        InterestCycle cycle = cycles.saveAndFlush(new InterestCycle(acctId, month, parmDate,
                totalInterest.setScale(2), before, account.getCurrBal()));
        return new Applied(cycle, true);
    }
}
