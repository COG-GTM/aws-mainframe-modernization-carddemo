package com.carddemo.account.posting;

import com.carddemo.common.security.InternalApi;
import com.carddemo.common.security.ServiceTokens;
import com.carddemo.common.traceability.CobolSource;
import jakarta.validation.Valid;
import jakarta.validation.constraints.NotNull;
import java.math.BigDecimal;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;

/**
 * {@code POST /internal/v1/postings} (architecture.md §5 C2): batch-service's POSTTRAN job applies CBTRN02C
 * {@code 2800-UPDATE-ACCOUNT-REC} here, since batch-service never writes the account schema (ADR-0004). 201 when
 * applied, 200 for a replay of the same TRAN-ID, account and amount (the stored result), 409 for the same TRAN-ID with
 * another account or amount, 404 when the account does not exist.
 */
@RestController
@RequestMapping("/internal/v1/postings")
@CobolSource(program = "CBTRN02C", paragraph = "2800-UPDATE-ACCOUNT-REC")
@InternalApi(callers = ServiceTokens.BATCH)
public class AccountPostingController {

    private final AccountPostingService service;

    public AccountPostingController(AccountPostingService service) {
        this.service = service;
    }

    /** Request body: TRAN-ID, XREF-ACCT-ID and DALYTRAN-AMT. */
    @CobolSource(program = "CBTRN02C", paragraph = "2800-UPDATE-ACCOUNT-REC")
    public record Request(@NotNull String tranId, @NotNull Long acctId, @NotNull BigDecimal amt) {
    }

    /** Response body: the account's balances after the posting. */
    @CobolSource(program = "CBTRN02C", paragraph = "2800-UPDATE-ACCOUNT-REC")
    public record Response(String tranId, String acctId, BigDecimal amt, BigDecimal currBalBefore,
                           BigDecimal currBal, BigDecimal currCycCredit, BigDecimal currCycDebit, boolean applied) {
    }

    @PostMapping
    @CobolSource(program = "CBTRN02C", paragraph = "2800-UPDATE-ACCOUNT-REC")
    public ResponseEntity<Response> post(@Valid @RequestBody Request request) {
        AccountPostingService.Applied result = service.post(request.tranId(), request.acctId(), request.amt());
        AccountPosting p = result.posting();
        Response body = new Response(p.getTranId(), String.format("%011d", p.getAcctId()), p.getAmt(),
                p.getCurrBalBefore(), p.getCurrBalAfter(), p.getCurrCycCreditAfter(), p.getCurrCycDebitAfter(),
                result.applied());
        return ResponseEntity.status(result.applied() ? HttpStatus.CREATED : HttpStatus.OK).body(body);
    }
}
