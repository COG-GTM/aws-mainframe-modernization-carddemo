package com.carddemo.batch.intcalc;

import com.carddemo.common.traceability.CobolSource;
import com.fasterxml.jackson.annotation.JsonIgnoreProperties;
import java.math.BigDecimal;
import java.util.Map;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.http.MediaType;
import org.springframework.stereotype.Component;
import org.springframework.web.client.RestClient;

/**
 * {@link AccountInterestCycles} over account-service {@code POST /internal/v1/interest-cycles}: 201 applied, 200 a
 * replay of the same PARM-DATE (already applied, nothing charged again); both return the stored cycle. Anything else
 * fails the call.
 */
@Component
@CobolSource(program = "CBACT04C", paragraph = "1050-UPDATE-ACCOUNT")
public class AccountServiceInterestCycles implements AccountInterestCycles {

    private final RestClient client;

    public AccountServiceInterestCycles(
            @Value("${carddemo.batch.account-service-url:http://localhost:8082}") String accountServiceUrl) {
        this.client = RestClient.create(accountServiceUrl);
    }

    @Override
    @CobolSource(program = "CBACT04C", paragraph = "1050-UPDATE-ACCOUNT", note = "REWRITE FD-ACCTFILE-REC")
    public BigDecimal apply(long acctId, String parmDate, BigDecimal totalInterest) {
        StoredCycle stored = client.post()
                .uri("/internal/v1/interest-cycles")
                .contentType(MediaType.APPLICATION_JSON)
                .body(Map.of("acctId", acctId, "parmDate", parmDate, "totalInterest", totalInterest))
                .retrieve()
                .body(StoredCycle.class);
        return stored == null ? null : stored.totalInterest();
    }

    /** The response fields INTCALC uses: the cycle's stored WS-TOTAL-INT. */
    @JsonIgnoreProperties(ignoreUnknown = true)
    @CobolSource(program = "CBACT04C", paragraph = "1050-UPDATE-ACCOUNT")
    record StoredCycle(BigDecimal totalInterest) {
    }
}
