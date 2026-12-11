package com.carddemo.batch.intcalc.file;

import com.carddemo.batch.intcalc.repository.FileStatusException;
import java.io.BufferedReader;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.NoSuchFileException;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

/**
 * Line-sequential access to fixed-length records (one record per line, as in {@code app/data/ASCII}).
 * Trailing CR characters are dropped and short lines are padded with spaces to the record length,
 * because the sample files trim trailing FILLER.
 */
final class FixedLengthRecords implements AutoCloseable {

    private final BufferedReader reader;
    private final int recordLength;
    private final String name;

    private FixedLengthRecords(BufferedReader reader, int recordLength, String name) {
        this.reader = reader;
        this.recordLength = recordLength;
        this.name = name;
    }

    static FixedLengthRecords open(Path path, int recordLength, String name) {
        try {
            return new FixedLengthRecords(Files.newBufferedReader(path, StandardCharsets.ISO_8859_1), recordLength, name);
        } catch (NoSuchFileException e) {
            throw new FileStatusException("35", "ERROR OPENING " + name + ": " + path, e);
        } catch (IOException e) {
            throw new FileStatusException("37", "ERROR OPENING " + name + ": " + path, e);
        }
    }

    static List<String> readAll(Path path, int recordLength, String name) {
        List<String> records = new ArrayList<>();
        try (FixedLengthRecords in = open(path, recordLength, name)) {
            for (String r = in.next(); r != null; r = in.next()) {
                records.add(r);
            }
        }
        return records;
    }

    /** Next record padded to the record length, or {@code null} at end of file. */
    String next() {
        String line;
        try {
            do {
                line = reader.readLine();
            } while (line != null && line.isBlank());
        } catch (IOException e) {
            throw new FileStatusException("30", "ERROR READING " + name, e);
        }
        if (line == null) {
            return null;
        }
        if (line.endsWith("\r")) {
            line = line.substring(0, line.length() - 1);
        }
        if (line.length() > recordLength) {
            throw new FileStatusException("04", "RECORD LONGER THAN " + recordLength + " IN " + name);
        }
        return line + " ".repeat(recordLength - line.length());
    }

    @Override
    public void close() {
        try {
            reader.close();
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }
}
