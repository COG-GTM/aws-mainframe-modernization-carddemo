package com.aws.carddemo.service;

import com.aws.carddemo.domain.Account;
import com.aws.carddemo.domain.Card;
import com.aws.carddemo.domain.CardXref;
import com.aws.carddemo.domain.Customer;
import com.aws.carddemo.domain.Transaction;
import com.aws.carddemo.repository.AccountRepository;
import com.aws.carddemo.repository.CardRepository;
import com.aws.carddemo.repository.CardXrefRepository;
import com.aws.carddemo.repository.CustomerRepository;
import com.aws.carddemo.repository.TransactionRepository;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import java.io.BufferedWriter;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

/**
 * Supporting batch utilities:
 * CBEXPORT/CBIMPORT (multi-record export file, CVEXPORT layout -> JSON lines with a record type) and
 * CBACT01C/CBACT02C/CBACT03C/CBCUS01C (sequential print of the ACCT/CARD/XREF/CUST master files).
 */
@Service
public class DataExportService {

    private final CustomerRepository customers;
    private final AccountRepository accounts;
    private final CardXrefRepository xrefs;
    private final TransactionRepository transactions;
    private final CardRepository cards;
    private final ObjectMapper mapper;

    public DataExportService(CustomerRepository customers, AccountRepository accounts, CardXrefRepository xrefs,
                             TransactionRepository transactions, CardRepository cards, ObjectMapper mapper) {
        this.customers = customers;
        this.accounts = accounts;
        this.xrefs = xrefs;
        this.transactions = transactions;
        this.cards = cards;
        this.mapper = mapper;
    }

    /** EXPORT-REC-TYPE values used by CBEXPORT. */
    private Map<String, JpaRepository<?, ?>> sources() {
        Map<String, JpaRepository<?, ?>> m = new LinkedHashMap<>();
        m.put("C", customers);
        m.put("A", accounts);
        m.put("X", xrefs);
        m.put("T", transactions);
        m.put("D", cards);
        return m;
    }

    @Transactional(readOnly = true)
    public Map<String, Integer> export(Path file) {
        Map<String, Integer> counts = new LinkedHashMap<>();
        try {
            Files.createDirectories(file.toAbsolutePath().getParent());
            try (BufferedWriter w = com.aws.carddemo.util.PrivateFiles.newWriter(file)) {
                for (var e : sources().entrySet()) {
                    List<?> rows = e.getValue().findAll();
                    for (Object row : rows) {
                        w.write(mapper.writeValueAsString(Map.of("recordType", e.getKey(), "data", row)));
                        w.newLine();
                    }
                    counts.put(e.getKey(), rows.size());
                }
            }
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
        return counts;
    }

    @Transactional
    public Map<String, Integer> importFile(Path file) {
        Map<String, Integer> counts = new LinkedHashMap<>();
        try {
            for (String line : Files.readAllLines(file)) {
                if (line.isBlank()) {
                    continue;
                }
                JsonNode node = mapper.readTree(line);
                String type = node.path("recordType").asText();
                JsonNode data = node.path("data");
                // Insert-only: existing live records are never replaced by an older export.
                boolean inserted = switch (type) {
                    case "C" -> insert(customers, mapper.treeToValue(data, Customer.class),
                            Customer::getCustomerId);
                    case "A" -> insert(accounts, mapper.treeToValue(data, Account.class), Account::getAccountId);
                    case "X" -> insert(xrefs, mapper.treeToValue(data, CardXref.class), CardXref::getCardNumber);
                    case "T" -> insert(transactions, mapper.treeToValue(data, Transaction.class),
                            Transaction::getTransactionId);
                    case "D" -> insert(cards, mapper.treeToValue(data, Card.class), Card::getCardNumber);
                    default -> {
                        counts.merge("errors", 1, Integer::sum);
                        yield false;
                    }
                };
                if (inserted) {
                    counts.merge(type, 1, Integer::sum);
                } else if (sources().containsKey(type)) {
                    counts.merge("skippedExisting", 1, Integer::sum);
                }
            }
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
        return counts;
    }

    /** READACCT/READCARD/READXREF/READCUST: DISPLAY every record of the master files. */
    @Transactional(readOnly = true)
    public Map<String, Integer> listMasterFiles(Path outputDir) {
        Map<String, Integer> counts = new LinkedHashMap<>();
        counts.put("ACCTDATA", writeListing(outputDir.resolve("ACCTDATA.lst"), accounts.findAll()));
        counts.put("CARDDATA", writeListing(outputDir.resolve("CARDDATA.lst"), cards.findAll()));
        counts.put("CARDXREF", writeListing(outputDir.resolve("CARDXREF.lst"), xrefs.findAll()));
        counts.put("CUSTDATA", writeListing(outputDir.resolve("CUSTDATA.lst"), customers.findAll()));
        return counts;
    }

    private int writeListing(Path file, List<?> rows) {
        try {
            Files.createDirectories(file.toAbsolutePath().getParent());
            try (BufferedWriter w = com.aws.carddemo.util.PrivateFiles.newWriter(file)) {
                for (Object row : rows) {
                    w.write(mapper.writeValueAsString(row));
                    w.newLine();
                }
            }
            return rows.size();
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    private static <T, I> boolean insert(JpaRepository<T, I> repo, T entity, java.util.function.Function<T, I> id) {
        if (repo.existsById(id.apply(entity))) {
            return false;
        }
        repo.save(entity);
        return true;
    }
}
