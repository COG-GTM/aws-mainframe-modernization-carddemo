package com.carddemo.transaction.posting;

import com.carddemo.common.error.CicsResp;
import com.carddemo.common.error.CicsRespException;
import com.carddemo.common.security.InternalApi;
import com.carddemo.common.security.ServiceTokens;
import com.carddemo.common.traceability.CobolSource;
import jakarta.validation.Valid;
import jakarta.validation.constraints.NotNull;
import java.math.BigDecimal;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PathVariable;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;

/**
 * {@code /internal/v1/postings} (architecture.md §5 C2): batch-service's POSTTRAN job posts each valid daily
 * transaction here, since batch-service never writes the transaction schema (ADR-0004). POST: 201 posted, 200 a replay
 * of the same content (the stored result), 409 other content for a posted TRAN-ID or a TRAN-ID already in TRANSACT.
 * GET: the stored posting (200) or 404, which POSTTRAN asks before {@code 1500-VALIDATE-TRAN} on a restart.
 */
@RestController
@RequestMapping("/internal/v1/postings")
@CobolSource(program = "CBTRN02C", paragraph = "2000-POST-TRANSACTION")
@InternalApi(callers = ServiceTokens.BATCH)
public class TransactionPostingController {

    private final TransactionPostingService service;

    public TransactionPostingController(TransactionPostingService service) {
        this.service = service;
    }

    /** Request body: XREF-ACCT-ID, the DALYTRAN-RECORD fields moved to TRAN-RECORD and the staged record's source. */
    @CobolSource(program = "CBTRN02C", paragraph = "2000-POST-TRANSACTION")
    public record Request(@NotNull String tranId, @NotNull Long acctId, @NotNull String typeCd, @NotNull Short catCd,
                          String source, String description, @NotNull BigDecimal amt, @NotNull Long merchantId,
                          String merchantName, String merchantCity, String merchantZip, String cardNum,
                          @NotNull String origTs, @NotNull String procTs, @NotNull Long sourceInstance,
                          @NotNull Integer sourceRecordSeq) {
    }

    /** Response body: the posted TRAN-ID and the TCATBALF balance before and after it. */
    @CobolSource(program = "CBTRN02C", paragraph = "2700-UPDATE-TCATBAL")
    public record Response(String tranId, String acctId, String typeCd, short catCd, BigDecimal amt,
                           boolean tcatbalCreated, BigDecimal tcatbalBefore, BigDecimal tcatbalAfter,
                           String contentSha256, boolean applied) {

        static Response of(PostingOutbox p, boolean applied) {
            return new Response(p.getTranId(), String.format("%011d", p.getAcctId()), p.getTypeCd(), p.getCatCd(),
                    p.getAmt(), p.isTcatbalCreated(), p.getTcatbalBefore(), p.getTcatbalAfter(),
                    p.getContentSha256(), applied);
        }
    }

    @PostMapping
    @CobolSource(program = "CBTRN02C", paragraph = "2000-POST-TRANSACTION")
    public ResponseEntity<Response> post(@Valid @RequestBody Request r) {
        TransactionPostingService.Applied result = service.post(new TransactionPostingService.Posting(r.tranId(),
                r.acctId(), r.typeCd(), r.catCd(), r.source(), r.description(), r.amt(), r.merchantId(),
                r.merchantName(), r.merchantCity(), r.merchantZip(), r.cardNum(), r.origTs(), r.procTs(),
                r.sourceInstance(), r.sourceRecordSeq()));
        return ResponseEntity.status(result.applied() ? HttpStatus.CREATED : HttpStatus.OK)
                .body(Response.of(result.posting(), result.applied()));
    }

    @GetMapping("/{tranId}")
    @CobolSource(program = "CBTRN02C", paragraph = "2000-POST-TRANSACTION", note = "already posted?")
    public Response get(@PathVariable String tranId) {
        return service.find(tranId).map(p -> Response.of(p, false)).orElseThrow(() -> new CicsRespException(
                CicsResp.NOTFND, "TRAN-ID " + tranId + " is not posted", "CBTRN02C", "2000-POST-TRANSACTION"));
    }
}
