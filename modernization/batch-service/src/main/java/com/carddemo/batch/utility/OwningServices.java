package com.carddemo.batch.utility;

import com.carddemo.common.traceability.CobolSource;
import com.carddemo.dataloader.Dataset;
import java.util.Base64;
import java.util.List;
import java.util.Map;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.http.MediaType;
import org.springframework.stereotype.Component;
import org.springframework.web.client.RestClient;

/**
 * {@link SystemOfRecord} over the owning services' {@code POST /internal/v1/bulk-loads/{table}} and
 * {@code .../unload-and-reset} (account-service: customers, accounts, card_xref; card-service: cards;
 * transaction-service: transactions). Records travel base64 encoded.
 */
@Component
@CobolSource(program = "COMBTRAN", note = "STEP10 REPRO into TRANSACT; also CBIMPORT's loads and TRANBKP's reset")
public class OwningServices implements SystemOfRecord {

    /** The bulk-load API's record list: base64 of each ASCII copybook record. */
    @CobolSource(program = "COMBTRAN", note = "STEP10 REPRO INFILE(TRANSACT)")
    record Records(List<String> records) {
    }

    private final Map<String, RestClient> clients;

    public OwningServices(
            @Value("${carddemo.batch.account-service-url:http://localhost:8082}") String accountServiceUrl,
            @Value("${carddemo.batch.card-service-url:http://localhost:8083}") String cardServiceUrl,
            @Value("${carddemo.batch.transaction-service-url:http://localhost:8084}") String transactionServiceUrl) {
        this.clients = Map.of("account", RestClient.create(accountServiceUrl), "card", RestClient.create(cardServiceUrl),
                "transaction", RestClient.create(transactionServiceUrl));
    }

    @Override
    @CobolSource(program = "COMBTRAN", note = "STEP10 REPRO INFILE(TRANSACT) OUTFILE(TRANVSAM)")
    public Result load(Dataset.Table table, List<byte[]> records) {
        Records body = new Records(records.stream().map(Base64.getEncoder()::encodeToString).toList());
        Result result = client(table).post()
                .uri("/internal/v1/bulk-loads/{table}", table.name())
                .contentType(MediaType.APPLICATION_JSON)
                .body(body)
                .retrieve()
                .body(Result.class);
        if (result == null) {
            throw new IllegalStateException("bulk load into " + table.qualified() + " returned no result");
        }
        return result;
    }

    @Override
    @CobolSource(program = "TRANBKP", note = "STEP05R REPRO to BKUP(+1), STEP05 DELETE CLUSTER")
    public List<byte[]> unloadAndReset(Dataset.Table table) {
        Records unloaded = client(table).post()
                .uri("/internal/v1/bulk-loads/{table}/unload-and-reset", table.name())
                .retrieve()
                .body(Records.class);
        if (unloaded == null) {
            throw new IllegalStateException("unload and reset of " + table.qualified() + " returned no records");
        }
        return unloaded.records().stream().map(Base64.getDecoder()::decode).toList();
    }

    private RestClient client(Dataset.Table table) {
        RestClient client = clients.get(table.schema());
        if (client == null) {
            throw new IllegalArgumentException("no owning service for " + table.qualified());
        }
        return client;
    }
}
