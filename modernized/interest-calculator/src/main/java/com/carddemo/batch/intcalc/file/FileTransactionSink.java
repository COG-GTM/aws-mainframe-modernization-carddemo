package com.carddemo.batch.intcalc.file;

import com.carddemo.batch.intcalc.domain.Transaction;
import com.carddemo.batch.intcalc.record.RecordCodecs;
import com.carddemo.batch.intcalc.repository.FileStatusException;
import com.carddemo.batch.intcalc.repository.TransactionSink;
import java.io.BufferedWriter;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

/** Writes 350-byte TRAN-RECORDs, one per line. */
public final class FileTransactionSink implements TransactionSink {

    private final BufferedWriter out;

    public FileTransactionSink(Path path) {
        try {
            this.out = Files.newBufferedWriter(path, StandardCharsets.ISO_8859_1);
        } catch (IOException e) {
            throw new FileStatusException("37", "ERROR OPENING TRANSACTION FILE: " + path, e);
        }
    }

    @Override
    public void write(Transaction transaction) {
        try {
            out.write(RecordCodecs.formatTransaction(transaction));
            out.newLine();
        } catch (IOException e) {
            throw new FileStatusException("30", "ERROR WRITING TRANSACTION RECORD", e);
        }
    }

    @Override
    public void close() {
        try {
            out.close();
        } catch (IOException e) {
            throw new FileStatusException("30", "ERROR CLOSING TRANSACTION FILE", e);
        }
    }
}
