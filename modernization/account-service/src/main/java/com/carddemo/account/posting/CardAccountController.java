package com.carddemo.account.posting;

import com.carddemo.account.domain.Account;
import com.carddemo.account.domain.AccountRepository;
import com.carddemo.account.domain.CardXref;
import com.carddemo.account.domain.CardXrefRepository;
import com.carddemo.common.error.CicsResp;
import com.carddemo.common.error.CicsRespException;
import com.carddemo.common.security.InternalApi;
import com.carddemo.common.security.ServiceTokens;
import com.carddemo.common.traceability.CobolSource;
import java.math.BigDecimal;
import org.springframework.transaction.annotation.Transactional;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;

/**
 * {@code GET /internal/v1/card-accounts/{cardNum}} (architecture.md §5 C2): the reads of CBTRN02C
 * {@code 1500-VALIDATE-TRAN}, served from the account schema so POSTTRAN validates against the live system of record
 * (later transactions in a run see the cycle totals earlier ones posted). 404 is {@code 1500-A-LOOKUP-XREF} INVALID
 * KEY (reject 100); {@code accountFound=false} is {@code 1500-B-LOOKUP-ACCT} INVALID KEY (reject 101).
 * {@code expirationDate} is ACCT-EXPIRAION-DATE as its X(10) text, spaces when unset.
 */
@RestController
@RequestMapping("/internal/v1/card-accounts")
@CobolSource(program = "CBTRN02C", paragraph = "1500-VALIDATE-TRAN")
@InternalApi(callers = ServiceTokens.BATCH)
public class CardAccountController {

    private final CardXrefRepository xrefs;
    private final AccountRepository accounts;

    public CardAccountController(CardXrefRepository xrefs, AccountRepository accounts) {
        this.xrefs = xrefs;
        this.accounts = accounts;
    }

    /** XREF-ACCT-ID and the ACCOUNT-RECORD fields 1500-B-LOOKUP-ACCT tests. */
    @CobolSource(program = "CBTRN02C", paragraph = "1500-B-LOOKUP-ACCT")
    public record CardAccount(String cardNum, String acctId, boolean accountFound, BigDecimal creditLimit,
                              BigDecimal currCycCredit, BigDecimal currCycDebit, String expirationDate) {
    }

    @GetMapping("/{cardNum}")
    @Transactional(readOnly = true)
    @CobolSource(program = "CBTRN02C", paragraph = "1500-A-LOOKUP-XREF")
    public CardAccount get(@PathVariable String cardNum) {
        CardXref xref = xrefs.findById(cardNum).orElseThrow(() -> new CicsRespException(CicsResp.NOTFND,
                "INVALID CARD NUMBER FOUND", "CBTRN02C", "1500-A-LOOKUP-XREF"));
        String acctId = String.format("%011d", xref.getAcctId());
        Account account = accounts.findById(xref.getAcctId()).orElse(null);
        if (account == null) {
            return new CardAccount(cardNum, acctId, false, null, null, null, null);
        }
        String expiration = account.getExpirationDate() == null ? " ".repeat(10)
                : account.getExpirationDate().toString();
        return new CardAccount(cardNum, acctId, true, account.getCreditLimit(), account.getCurrCycCredit(),
                account.getCurrCycDebit(), expiration);
    }
}
