package com.carddemo.batch.posttran;

import com.carddemo.common.security.InternalApiClients;
import com.carddemo.common.traceability.CobolSource;
import java.math.BigDecimal;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Optional;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.stereotype.Component;
import org.springframework.web.client.HttpClientErrorException;
import org.springframework.web.client.RestClient;
import org.springframework.web.client.RestClientException;
import org.springframework.web.client.RestClientResponseException;
import tools.jackson.databind.JsonNode;

/**
 * {@link PostingServices} over the internal APIs: account-service {@code /internal/v1/card-accounts} and
 * {@code /internal/v1/postings}, transaction-service {@code /internal/v1/postings}. A 409 from either posting API
 * (the TRAN-ID was posted with other content) becomes a {@link PostingConflictException}. Calls carry a cached service
 * JWT with the {@code BATCH} identity of the running job execution (ADR-0008 / architecture §10).
 */
@Component
@CobolSource(program = "CBTRN02C", paragraph = "2000-POST-TRANSACTION")
public class HttpPostingServices implements PostingServices {

    private final ObjectProvider<InternalApiClients> clients;
    private final String accountServiceUrl;
    private final String transactionServiceUrl;
    private RestClient accounts;
    private RestClient transactions;

    public HttpPostingServices(ObjectProvider<InternalApiClients> clients,
            @Value("${carddemo.batch.account-service-url:http://localhost:8082}") String accountServiceUrl,
            @Value("${carddemo.batch.transaction-service-url:http://localhost:8084}") String transactionServiceUrl) {
        this.clients = clients;
        this.accountServiceUrl = accountServiceUrl;
        this.transactionServiceUrl = transactionServiceUrl;
    }

    /** Resolved on first use, so jobs that never post run without client credentials. */
    private synchronized RestClient accounts() {
        if (accounts == null) {
            accounts = internal().forService(accountServiceUrl, "account-service");
        }
        return accounts;
    }

    private synchronized RestClient transactions() {
        if (transactions == null) {
            transactions = internal().forService(transactionServiceUrl, "transaction-service");
        }
        return transactions;
    }

    private InternalApiClients internal() {
        InternalApiClients internal = clients.getIfAvailable();
        if (internal == null) {
            throw new IllegalStateException(
                    "carddemo.internal-auth.client-secret is required to call /internal/v1 for POSTTRAN");
        }
        return internal;
    }

    @Override
    @CobolSource(program = "CBTRN02C", paragraph = "1500-A-LOOKUP-XREF")
    public Optional<CardAccount> cardAccount(String cardNum) {
        JsonNode body = get(accounts(), "/internal/v1/card-accounts/{id}", cardNum);
        if (body == null) {
            return Optional.empty();
        }
        boolean found = body.path("accountFound").asBoolean();
        return Optional.of(new CardAccount(Long.parseLong(body.path("acctId").asString()), found,
                found ? body.path("creditLimit").decimalValue() : null,
                found ? body.path("currCycCredit").decimalValue() : null,
                found ? body.path("currCycDebit").decimalValue() : null,
                found ? body.path("expirationDate").asString() : null));
    }

    @Override
    @CobolSource(program = "CBTRN02C", paragraph = "2000-POST-TRANSACTION")
    public Optional<Long> postedAccount(String tranId) {
        JsonNode body = get(transactions(), "/internal/v1/postings/{id}", tranId);
        return body == null ? Optional.empty() : Optional.of(Long.parseLong(body.path("acctId").asString()));
    }

    @Override
    @CobolSource(program = "CBTRN02C", paragraph = "2900-WRITE-TRANSACTION-FILE")
    public void postTransaction(Posting p) {
        Map<String, Object> body = new LinkedHashMap<>();
        body.put("tranId", p.tranId());
        body.put("acctId", p.acctId());
        body.put("typeCd", p.typeCd());
        body.put("catCd", p.catCd());
        body.put("source", p.source());
        body.put("description", p.description());
        body.put("amt", p.amt());
        body.put("merchantId", p.merchantId());
        body.put("merchantName", p.merchantName());
        body.put("merchantCity", p.merchantCity());
        body.put("merchantZip", p.merchantZip());
        body.put("cardNum", p.cardNum());
        body.put("origTs", p.origTs());
        body.put("procTs", p.procTs());
        body.put("sourceInstance", p.sourceInstance());
        body.put("sourceRecordSeq", p.sourceRecordSeq());
        post(transactions(), body, p.tranId());
    }

    @Override
    @CobolSource(program = "CBTRN02C", paragraph = "2800-UPDATE-ACCOUNT-REC")
    public void postAccount(String tranId, long acctId, BigDecimal amt) {
        Map<String, Object> body = new LinkedHashMap<>();
        body.put("tranId", tranId);
        body.put("acctId", acctId);
        body.put("amt", amt);
        post(accounts(), body, tranId);
    }

    /** Null only for a 404 from the service itself: a token-endpoint failure is not a lookup miss. */
    private static JsonNode get(RestClient client, String uri, String id) {
        try {
            return client.get().uri(uri, id).exchange((request, response) -> {
                int status = response.getStatusCode().value();
                if (status == HttpStatus.NOT_FOUND.value()) {
                    return null;
                }
                if (response.getStatusCode().isError()) {
                    throw new IllegalStateException("GET " + uri + " failed: HTTP " + status);
                }
                return response.bodyTo(JsonNode.class);
            });
        } catch (RestClientException e) {
            throw failed("GET " + uri, e);
        }
    }

    private static void post(RestClient client, Map<String, Object> body, String tranId) {
        try {
            client.post().uri("/internal/v1/postings").contentType(MediaType.APPLICATION_JSON).body(body)
                    .retrieve().toBodilessEntity();
        } catch (HttpClientErrorException e) {
            if (e.getStatusCode().isSameCodeAs(HttpStatus.CONFLICT)) {
                throw new PostingConflictException(tranId, e.getResponseBodyAsString());
            }
            throw failed("POST /internal/v1/postings", e);
        } catch (RestClientException e) {
            throw failed("POST /internal/v1/postings", e);
        }
    }

    /** The URI template and status only: the expanded path and the body can carry a card number. */
    private static IllegalStateException failed(String request, RestClientException e) {
        String status = e instanceof RestClientResponseException r ? "HTTP " + r.getStatusCode().value()
                : e.getClass().getSimpleName();
        return new IllegalStateException(request + " failed: " + status);
    }
}
