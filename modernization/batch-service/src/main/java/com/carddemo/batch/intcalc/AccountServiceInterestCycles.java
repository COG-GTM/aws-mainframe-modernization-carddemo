package com.carddemo.batch.intcalc;

import com.carddemo.common.security.InternalApiClients;
import com.carddemo.common.traceability.CobolSource;
import com.fasterxml.jackson.annotation.JsonIgnoreProperties;
import java.math.BigDecimal;
import java.util.Map;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.http.MediaType;
import org.springframework.stereotype.Component;
import org.springframework.web.client.RestClient;

/**
 * {@link AccountInterestCycles} over account-service {@code POST /internal/v1/interest-cycles}: 201 applied, 200 a
 * replay of the same PARM-DATE (already applied, nothing charged again); both return the stored cycle. Anything else
 * fails the call. Calls carry a cached service JWT with the {@code BATCH} identity of the running job execution
 * (ADR-0008 / architecture §10).
 */
@Component
@CobolSource(program = "CBACT04C", paragraph = "1050-UPDATE-ACCOUNT")
public class AccountServiceInterestCycles implements AccountInterestCycles {

    private final ObjectProvider<InternalApiClients> clients;
    private final String accountServiceUrl;
    private RestClient client;

    public AccountServiceInterestCycles(ObjectProvider<InternalApiClients> clients,
            @Value("${carddemo.batch.account-service-url:http://localhost:8082}") String accountServiceUrl) {
        this.clients = clients;
        this.accountServiceUrl = accountServiceUrl;
    }

    /** Resolved on first use, so jobs that never call account-service run without client credentials. */
    private synchronized RestClient client() {
        if (client == null) {
            InternalApiClients internal = clients.getIfAvailable();
            if (internal == null) {
                throw new IllegalStateException(
                        "carddemo.internal-auth.client-secret is required to call account-service /internal/v1");
            }
            client = internal.forService(accountServiceUrl, "account-service");
        }
        return client;
    }

    @Override
    @CobolSource(program = "CBACT04C", paragraph = "1050-UPDATE-ACCOUNT", note = "REWRITE FD-ACCTFILE-REC")
    public BigDecimal apply(long acctId, String parmDate, BigDecimal totalInterest) {
        StoredCycle stored = client().post()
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
