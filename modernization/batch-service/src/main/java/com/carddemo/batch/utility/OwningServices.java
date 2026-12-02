package com.carddemo.batch.utility;

import com.carddemo.common.security.InternalApiClients;
import com.carddemo.common.traceability.CobolSource;
import com.carddemo.dataloader.Dataset;
import java.util.Base64;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.http.MediaType;
import org.springframework.stereotype.Component;
import org.springframework.web.client.RestClient;

/**
 * {@link SystemOfRecord} over the owning services' {@code /internal/v1/bulk-loads/{table}} (POST loads, GET unloads)
 * and {@code .../delete} (account-service: customers, accounts, card_xref; card-service: cards;
 * transaction-service: transactions). Records travel base64 encoded.
 */
@Component
@CobolSource(program = "COMBTRAN", note = "STEP10 REPRO into TRANSACT; also CBIMPORT's loads and TRANBKP's reset")
public class OwningServices implements SystemOfRecord {

    /** The bulk-load API's record list: base64 of each ASCII copybook record. */
    @CobolSource(program = "COMBTRAN", note = "STEP10 REPRO INFILE(TRANSACT)")
    record Records(List<String> records) {
    }

    private final ObjectProvider<InternalApiClients> internal;
    private final Map<String, String> urls;
    private final Map<String, RestClient> clients = new HashMap<>();

    public OwningServices(ObjectProvider<InternalApiClients> internal,
            @Value("${carddemo.batch.account-service-url:http://localhost:8082}") String accountServiceUrl,
            @Value("${carddemo.batch.card-service-url:http://localhost:8083}") String cardServiceUrl,
            @Value("${carddemo.batch.transaction-service-url:http://localhost:8084}") String transactionServiceUrl) {
        this.internal = internal;
        this.urls = Map.of("account", accountServiceUrl, "card", cardServiceUrl, "transaction", transactionServiceUrl);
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
    @CobolSource(program = "TRANBKP", note = "STEP05R REPRO INFILE(FILEIN)")
    public List<byte[]> unload(Dataset.Table table) {
        Records unloaded = client(table).get()
                .uri("/internal/v1/bulk-loads/{table}", table.name())
                .retrieve()
                .body(Records.class);
        if (unloaded == null) {
            throw new IllegalStateException("unload of " + table.qualified() + " returned no records");
        }
        return unloaded.records().stream().map(Base64.getDecoder()::decode).toList();
    }

    /** The delete API's answer. */
    @CobolSource(program = "TRANBKP", note = "STEP05 DELETE CLUSTER")
    record Deleted(int deleted) {
    }

    @Override
    @CobolSource(program = "TRANBKP", note = "STEP05 DELETE CLUSTER: the rows in TRANSACT.BKUP(+1)")
    public int delete(Dataset.Table table, List<byte[]> records) {
        Records body = new Records(records.stream().map(Base64.getEncoder()::encodeToString).toList());
        Deleted deleted = client(table).post()
                .uri("/internal/v1/bulk-loads/{table}/delete", table.name())
                .contentType(MediaType.APPLICATION_JSON)
                .body(body)
                .retrieve()
                .body(Deleted.class);
        if (deleted == null) {
            throw new IllegalStateException("delete from " + table.qualified() + " returned no result");
        }
        return deleted.deleted();
    }

    @Override
    @CobolSource(program = "DISCGRP", note = "STEP05 DELETE + STEP10 DEFINE CLUSTER")
    public int truncate(Dataset.Table table) {
        Deleted deleted = client(table).post()
                .uri("/internal/v1/bulk-loads/{table}/truncate", table.name())
                .retrieve()
                .body(Deleted.class);
        if (deleted == null) {
            throw new IllegalStateException("truncate of " + table.qualified() + " returned no result");
        }
        return deleted.deleted();
    }

    /** The owning service's client with the job's BATCH token, resolved on first use like INTCALC's. */
    private synchronized RestClient client(Dataset.Table table) {
        String url = urls.get(table.schema());
        if (url == null) {
            throw new IllegalArgumentException("no owning service for " + table.qualified());
        }
        return clients.computeIfAbsent(table.schema(), schema -> {
            InternalApiClients clients = internal.getIfAvailable();
            if (clients == null) {
                throw new IllegalStateException(
                        "carddemo.internal-auth.client-secret is required to call " + schema + "-service /internal/v1");
            }
            return clients.forService(url, schema + "-service");
        });
    }
}
