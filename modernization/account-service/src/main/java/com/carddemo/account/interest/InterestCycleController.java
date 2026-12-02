package com.carddemo.account.interest;

import com.carddemo.common.security.InternalApi;
import com.carddemo.common.security.ServiceTokens;
import com.carddemo.common.traceability.CobolSource;
import jakarta.validation.Valid;
import jakarta.validation.constraints.NotNull;
import jakarta.validation.constraints.Pattern;
import java.math.BigDecimal;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;

/**
 * {@code POST /internal/v1/interest-cycles} (architecture.md §5.2): batch-service's INTCALC job applies CBACT04C
 * {@code 1050-UPDATE-ACCOUNT} here, since batch-service never writes the account schema (ADR-0004). 201 when applied,
 * 200 for a replay with the same PARM-DATE (the stored result), 409 for another PARM-DATE of the same month.
 * Only a running batch-service job execution may call it: the {@code BATCH} service identity (ADR-0008 /
 * architecture §10, L37).
 */
@RestController
@InternalApi(callers = ServiceTokens.BATCH)
@RequestMapping("/internal/v1/interest-cycles")
@CobolSource(program = "CBACT04C", paragraph = "1050-UPDATE-ACCOUNT")
public class InterestCycleController {

    private final InterestCycleService service;

    public InterestCycleController(InterestCycleService service) {
        this.service = service;
    }

    /** Request body: account, JCL PARM-DATE and WS-TOTAL-INT. */
    @CobolSource(program = "CBACT04C", paragraph = "1050-UPDATE-ACCOUNT")
    public record Request(@NotNull Long acctId, @NotNull @Pattern(regexp = "[0-9]{4}(0[1-9]|1[0-2])[0-9 ]{0,4}") String parmDate,
                          @NotNull BigDecimal totalInterest) {
    }

    /** Response body: the applied cycle and the account balance before and after it. */
    @CobolSource(program = "CBACT04C", paragraph = "1050-UPDATE-ACCOUNT")
    public record Response(String acctId, String cycleMonth, String parmDate, BigDecimal totalInterest,
                           BigDecimal currBalBefore, BigDecimal currBalAfter, boolean applied) {
    }

    @PostMapping
    @CobolSource(program = "CBACT04C", paragraph = "1050-UPDATE-ACCOUNT")
    public ResponseEntity<Response> apply(@Valid @RequestBody Request request) {
        InterestCycleService.Applied result = service.apply(request.acctId(), request.parmDate(),
                request.totalInterest());
        InterestCycle c = result.cycle();
        Response body = new Response(String.format("%011d", c.getAcctId()), c.getCycleMonth(), c.getParmDate(),
                c.getTotalInterest(), c.getCurrBalBefore(), c.getCurrBalAfter(), result.applied());
        return ResponseEntity.status(result.applied() ? HttpStatus.CREATED : HttpStatus.OK).body(body);
    }
}
