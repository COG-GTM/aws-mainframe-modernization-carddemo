package com.carddemo.batch.intcalc.file;

import com.carddemo.batch.intcalc.domain.Account;
import com.carddemo.batch.intcalc.record.RecordCodecs;
import com.carddemo.batch.intcalc.repository.AccountRepository;
import com.carddemo.batch.intcalc.repository.FileStatusException;
import java.io.BufferedWriter;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Optional;

/**
 * Loads ACCTFILE into memory; rewritten records are written back (in original order) to
 * {@code outputPath} on close, which may be the input path to update in place like the VSAM file.
 * Close runs on abend too, so rewrites done before the failure persist, as they would on VSAM.
 */
public final class FileAccountRepository implements AccountRepository {

    private final Map<Long, Account> accounts = new LinkedHashMap<>();
    private final Path outputPath;
    private boolean dirty;

    public FileAccountRepository(Path inputPath, Path outputPath) {
        this.outputPath = outputPath;
        for (String record : FixedLengthRecords.readAll(inputPath, RecordCodecs.ACCOUNT_LENGTH, "ACCOUNT FILE")) {
            Account account = RecordCodecs.parseAccount(record);
            if (accounts.putIfAbsent(account.getAcctId(), account) != null) {
                throw new FileStatusException("22", "DUPLICATE ACCOUNT KEY: " + account.getAcctId());
            }
        }
    }

    @Override
    public Optional<Account> findById(long acctId) {
        return Optional.ofNullable(accounts.get(acctId)).map(Account::new);
    }

    @Override
    public void rewrite(Account account) {
        if (!accounts.containsKey(account.getAcctId())) {
            throw new FileStatusException("23", "ACCOUNT NOT ON FILE FOR REWRITE: " + account.getAcctId());
        }
        accounts.put(account.getAcctId(), new Account(account));
        dirty = true;
    }

    @Override
    public void close() {
        if (!dirty) {
            return;
        }
        try (BufferedWriter out = Files.newBufferedWriter(outputPath, StandardCharsets.ISO_8859_1)) {
            for (Account account : accounts.values()) {
                out.write(RecordCodecs.formatAccount(account));
                out.newLine();
            }
        } catch (IOException e) {
            throw new FileStatusException("30", "ERROR CLOSING ACCOUNT FILE", e);
        }
    }
}
