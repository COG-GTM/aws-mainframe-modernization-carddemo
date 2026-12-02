package com.carddemo.batch.posttran;

import com.carddemo.common.traceability.CobolSource;
import java.math.BigDecimal;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Optional;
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
 * (the TRAN-ID was posted with other content) becomes a {@link PostingConflictException}.
 */
@Component
@CobolSource(program = "CBTRN02C", paragraph = "2000-POST-TRANSACTION")
public class HttpPostingServices implements PostingServices {

    private final RestClient accounts;
    private final RestClient transactions;

    public HttpPostingServices(
            @Value("${carddemo.batch.account-service-url:http://localhost:8082}") String accountServiceUrl,
            @Value("${carddemo.batch.transaction-service-url:http://localhost:8084}") String transactionServiceUrl) {
        this.accounts = RestClient.create(accountServiceUrl);
        this.transactions = RestClient.create(transactionServiceUrl);
    }

    @Override
    @CobolSource(program = "CBTRN02C", paragraph = "1500-A-LOOKUP-XREF")
    public Optional<CardAccount> cardAccount(String cardNum) {
        JsonNode body = get(accounts, "/internal/v1/card-accounts/{id}", cardNum);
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
        JsonNode body = get(transactions, "/internal/v1/postings/{id}", tranId);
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
        post(transactions, body, p.tranId());
    }

    @Override
    @CobolSource(program = "CBTRN02C", paragraph = "2800-UPDATE-ACCOUNT-REC")
    public void postAccount(String tranId, long acctId, BigDecimal amt) {
        Map<String, Object> body = new LinkedHashMap<>();
        body.put("tranId", tranId);
        body.put("acctId", acctId);
        body.put("amt", amt);
        post(accounts, body, tranId);
    }

    private static JsonNode get(RestClient client, String uri, String id) {
        try {
            return client.get().uri(uri, id).retrieve().body(JsonNode.class);
        } catch (HttpClientErrorException.NotFound e) {
            return null;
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
