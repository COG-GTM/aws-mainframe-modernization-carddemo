package com.carddemo.verification;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.LocalDate;
import java.time.format.DateTimeFormatter;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.function.UnaryOperator;

/**
 * s6.1 inputs for the multi-day NIGHTLY golden set, generated from the fabricated app/data samples only (no real names
 * or addresses are written; the sample personal data is itself generated). The base data gives every disclosure-group
 * path of CBACT04C {@code 1200-GET-INTEREST-RATE} (own group, zero rate, unknown group and blank group, the last two
 * reading the DEFAULT rows) and the edge accounts POSTTRAN's {@code 1500-VALIDATE-TRAN} needs; each business day gets its
 * own DALYTRAN with every CBTRN02C reject reason (100, 101, 102, 103, and 102 overwritten by 103).
 */
final class NightlyChainFixtures {

    /** Card whose CARD-XREF-RECORD points at no account: reject 101 for every DALYTRAN on it. */
    static final String ORPHAN_CARD = "0500024453765740";
    static final String NO_ACCOUNT = "99999999999";
    static final String UNKNOWN_CARD = "9999999999999999";
    /** ACCT-EXPIRAION-DATE of the leap-day account: valid on 2024-02-29, expired from 2024-03-01 (reject 103). */
    static final String LEAP_EXPIRY = "2024-02-29";
    static final String FAR_EXPIRY = "2030-12-31";
    static final int DAILY_SAMPLES = 60;
    /**
     * DALYTRAN-AMT +99,999.99 for the 102 probes: far above the account's limit, yet small enough that
     * {@code WS-TEMP-BAL} (PIC S9(09)V99) cannot wrap below the limit when the day already credited the account.
     */
    static final String OVER_LIMIT = "0000999999I";
    /** DALYTRAN sequence of the probes after the samples, and the CBTRN02C reason each one gets. */
    static final Map<Integer, String> PROBES = Map.of(DAILY_SAMPLES + 1, "0100", DAILY_SAMPLES + 2, "0101",
            DAILY_SAMPLES + 3, "0102", DAILY_SAMPLES + 4, "0103", DAILY_SAMPLES + 5, "0103");
    static final int LEAP_PROBE = DAILY_SAMPLES + 6;

    private NightlyChainFixtures() {
    }

    /** CARD-XREF-RECORD lines 2 and 3 (after the orphan card): the leap-day account's card and the over-limit one's. */
    record EdgeCards(String orphanAcct, String leapCard, String leapAcct, String limitCard, String limitAcct) {
    }

    static EdgeCards edgeCards(Path ascii) throws IOException {
        List<String> xref = Files.readAllLines(ascii.resolve("cardxref.txt"), StandardCharsets.ISO_8859_1);
        return new EdgeCards(xref.get(0).substring(25, 36), xref.get(1).substring(0, 16), xref.get(1).substring(25, 36),
                xref.get(2).substring(0, 16), xref.get(2).substring(25, 36));
    }

    /**
     * Base data edits (CBACT04C 1200-GET-INTEREST-RATE / 1200-A-GET-DEFAULT-INT-RATE, CBTRN02C 1500-A-LOOKUP-XREF and
     * 1500-B-LOOKUP-ACCT): ACCT-GROUP-ID (offset 112) cycles A000000000 (own DISCGRP rows), ZEROAPR (rate 0), NOSUCHGRP
     * (no DISCGRP row: DEFAULT fallback) and blank (DEFAULT fallback), with A000000000 rates unique per type/category; the
     * edge accounts get their expiration dates.
     */
    static Map<String, UnaryOperator<String>> baseEdits(EdgeCards edges) {
        String[] groups = {"A000000000", "ZEROAPR   ", "NOSUCHGRP ", null};
        int[] line = {0};
        Map<String, UnaryOperator<String>> edits = new HashMap<>();
        edits.put("acctdata.txt", record -> {
            if (record.length() < 122) {
                return record;
            }
            String group = groups[line[0]++ % groups.length];
            String out = group == null ? record : record.substring(0, 112) + group + record.substring(122);
            String acct = out.substring(0, 11);
            String expiry = acct.equals(edges.leapAcct()) ? LEAP_EXPIRY : acct.equals(edges.limitAcct()) ? FAR_EXPIRY
                    : null;
            return expiry == null ? out : out.substring(0, 58) + expiry + out.substring(68);
        });
        // DIS-INT-RATE (offset 16, PIC S9(04)V99) of each A000000000 row becomes 2T.C0 for type T, category C: unique per
        // type/category and unlike any DEFAULT rate, so reading the wrong DISCGRP row changes INTCALC
        edits.put("discgrp.txt", record -> record.startsWith("A000000000") && record.length() >= 22
                ? record.substring(0, 16) + "002" + record.charAt(11) + record.charAt(15) + "{" + record.substring(22)
                : record);
        return edits;
    }

    /**
     * CARDXREF of the days without INTCALC: {@link #ORPHAN_CARD} points at no account, so CBTRN02C rejects its records
     * with 101. The month-end day keeps the clean file: with an orphan, CBACT04C {@code 1110-GET-XREF-DATA} and CBSTM03A
     * {@code 3000-ACCTFILE-GET} abend (U0999), on the mainframe as under GnuCOBOL.
     */
    static Path orphanXref(Path ascii, Path target) throws IOException {
        List<String> out = new ArrayList<>();
        for (String record : Files.readAllLines(ascii.resolve("cardxref.txt"), StandardCharsets.ISO_8859_1)) {
            out.add(record.startsWith(ORPHAN_CARD) ? record.substring(0, 25) + NO_ACCOUNT + record.substring(36)
                    : record);
        }
        Files.createDirectories(target.getParent());
        return Files.write(target, out, StandardCharsets.ISO_8859_1);
    }

    /**
     * Business day {@code day} (1-based): {@value #DAILY_SAMPLES} sample records (a different slice each day) dated
     * {@code date}, then the reject paths and the leap-day account's purchase. TRAN-ID is D + yyyymmdd + sequence, so
     * it never meets CBACT04C's {@code PARM-DATE + WS-TRANID-SUFFIX} interest TRAN-IDs.
     */
    static List<String> dalytran(List<String> samples, EdgeCards edges, int day, LocalDate date) {
        String ymd = date.format(DateTimeFormatter.BASIC_ISO_DATE);
        String iso = date.toString();
        List<String> out = new ArrayList<>();
        int seq = 0;
        for (int i = 0; i < DAILY_SAMPLES; i++) {
            String r = pad(samples.get(((day - 1) * DAILY_SAMPLES + i) % samples.size()));
            out.add(id(ymd, ++seq) + r.substring(16, 278) + iso + r.substring(288));
        }
        String template = pad(samples.get(0));
        String purchase = template.substring(16, 278) + iso + template.substring(288);
        out.add(id(ymd, ++seq) + splice(purchase, 262 - 16, UNKNOWN_CARD));                       // 100
        out.add(id(ymd, ++seq) + splice(purchase, 262 - 16, ORPHAN_CARD));                        // 101
        String limit = splice(purchase, 262 - 16, edges.limitCard());
        out.add(id(ymd, ++seq) + splice(limit, 132 - 16, OVER_LIMIT));                          // 102
        out.add(id(ymd, ++seq) + splice(limit, 278 - 16, "2099-01-01"));                           // 103
        out.add(id(ymd, ++seq) + splice(splice(limit, 132 - 16, OVER_LIMIT), 278 - 16, "2099-01-01")); // 102 -> 103
        // posts up to 2024-02-29 (expiration = transaction date), 103 on 2024-03-01
        out.add(id(ymd, ++seq) + splice(purchase, 262 - 16, edges.leapCard()));
        return out;
    }

    private static String id(String ymd, int seq) {
        return "D" + ymd + "%07d".formatted(seq);
    }

    private static String pad(String record) {
        String r = record.endsWith("\r") ? record.substring(0, record.length() - 1) : record;
        return String.format("%-350.350s", r);
    }

    private static String splice(String record, int offset, String value) {
        return record.substring(0, offset) + value + record.substring(offset + value.length());
    }
}
