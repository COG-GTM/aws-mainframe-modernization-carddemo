package com.carddemo.verification;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Comparator;
import java.util.List;
import java.util.function.IntFunction;

/**
 * Generated inputs for the s4.5 report and statement jobs. TRANSACT has no sample file, so its state is built from
 * {@code app/data/ASCII/dailytran.txt} (the transactions POSTTRAN posts) with a TRAN-PROC-TS per record. The DFSORT
 * steps the GnuCOBOL reference cannot run are re-done here, independently of the Java jobs, straight from their JCL:
 * TRANREPT STEP05R (INCLUDE on TRAN-PROC-DT, SORT on TRAN-CARD-NUM) and CREASTMT STEP010 (SORT card + id, OUTREC).
 * Nothing here is checked in: the fixtures are written under {@code target/golden} at test time.
 */
final class ReportFixtures {

    static final int TRAN_LRECL = 350;

    private ReportFixtures() {
    }

    /** TRANSACT in key order with TRAN-PROC-TS {@code date(i)} + the time of TRAN-ORIG-TS, as LS records. */
    static List<String> transact(Path data, IntFunction<String> procDate) throws IOException {
        List<String> daily = Files.readAllLines(data.resolve("ASCII/dailytran.txt"), StandardCharsets.ISO_8859_1);
        List<String> out = new java.util.ArrayList<>();
        for (int i = 0; i < daily.size(); i++) {
            String r = daily.get(i);
            out.add(r.substring(0, 304) + procDate.apply(i) + r.substring(288, 304) + r.substring(330));
        }
        out.sort(Comparator.comparing(r -> r.substring(0, 16)));
        return out;
    }

    /** Most records posted in June 2022, every tenth by the frozen 2022-07-18 clock (outside the JCL window). */
    static String postedDate(int i) {
        return i % 10 == 9 ? "2022-07-18" : "2022-06-10";
    }

    /** Posting dates spread over 2022-06-01 .. 2022-06-28, all inside the SORT window. */
    static String spreadDate(int i) {
        return "2022-06-%02d".formatted(1 + i * 7 % 28);
    }

    static byte[] lineSequential(List<String> records) {
        return (String.join("\n", records) + "\n").getBytes(StandardCharsets.ISO_8859_1);
    }

    static byte[] fixed(List<String> records) {
        ByteArrayOutputStream out = new ByteArrayOutputStream();
        records.forEach(r -> out.writeBytes(r.getBytes(StandardCharsets.ISO_8859_1)));
        return out.toByteArray();
    }

    /** DATEPARM: {@code start} + one byte + {@code end} in an 80-byte record. */
    static byte[] dateParm(String start, String end) {
        return fixed(List.of(String.format("%-80s", start + " " + end)));
    }

    /** TRANREPT STEP05R: {@code INCLUDE COND=(305,10,CH,GE,start,AND,305,10,CH,LE,end)}, SORT 263,16 ascending. */
    static byte[] tranreptSort(List<String> transact, String start, String end) {
        return fixed(transact.stream()
                .filter(r -> r.substring(304, 314).compareTo(start) >= 0 && r.substring(304, 314).compareTo(end) <= 0)
                .sorted(Comparator.comparing(r -> r.substring(262, 278))).toList());
    }

    /** CREASTMT STEP010: SORT (263,16,CH,A,1,16,CH,A), OUTREC (1:263,16,17:1,262,279:279,50), blank to LRECL. */
    static byte[] creastmtSort(List<String> transact) {
        return lineSequential(transact.stream()
                .sorted(Comparator.comparing((String r) -> r.substring(262, 278)).thenComparing(r -> r.substring(0, 16)))
                .map(r -> String.format("%-350s", r.substring(262, 278) + r.substring(0, 262) + r.substring(278, 328)))
                .toList());
    }

    /**
     * PRTCATBL TCATBALF: every sample record twice, in reverse key order, with varied TRANCAT-TYPE-CD, TRANCAT-CD and
     * signed TRAN-CAT-BAL (the samples are all type 01, category 0001, balance zero), so the SORT keys and the EDIT of
     * a negative balance are exercised. LS records of 50 bytes.
     */
    static byte[] tcatbal(Path data) throws IOException {
        List<String> samples = Files.readAllLines(data.resolve("ASCII/tcatbal.txt"), StandardCharsets.ISO_8859_1);
        String[] types = {"03", "01", "02"};
        String[] categories = {"0010", "0002", "0001"};
        String[] balances = {"0000012345{", "0012345678J", "9999999999I", "0000000000}"};
        List<String> out = new java.util.ArrayList<>();
        for (int i = samples.size() - 1, n = 0; i >= 0; i--) {
            String r = String.format("%-50s", samples.get(i));
            for (int copy = 0; copy < 2; copy++, n++) {
                out.add(r.substring(0, 11) + types[(n + copy) % 3] + categories[(n / 3 + copy) % 3]
                        + balances[n % 4] + r.substring(28, 50));
            }
        }
        return lineSequential(out);
    }
}
