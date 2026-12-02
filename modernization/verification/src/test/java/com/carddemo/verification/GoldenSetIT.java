package com.carddemo.verification;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.common.testsupport.CarddemoPaths;
import com.carddemo.common.testsupport.CarddemoPostgres;
import com.carddemo.common.testsupport.ServiceTokenFixture;
import java.io.IOException;
import java.net.ServerSocket;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.math.BigDecimal;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.sql.Connection;
import java.sql.DriverManager;
import java.sql.ResultSet;
import java.sql.Statement;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.function.IntFunction;
import java.util.function.UnaryOperator;
import java.util.stream.Collectors;
import org.flywaydb.core.Flyway;
import org.junit.jupiter.api.Assumptions;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

/**
 * g-harness (s4.2, ADR-0013): each batch program runs under GnuCOBOL and as its Java job on the same input, then
 * {@code data-loader --golden} compares every output dataset byte for byte and field by field. The Java side runs as
 * shipped: the s3.3 load ({@code data-loader --replace}), the s3.4 unload as the job's KSDS input, {@code java -jar
 * batch-service.jar --job=...}, and the s3.4 unload of the KSDS state afterwards (TRANSACT through
 * {@code --unload-outputs}). Reports go to {@code target/golden/<JOB>.txt}.
 *
 * <p>Without {@code cobc} on the PATH the harness is skipped, unless {@code -Dgolden.required=true} (or
 * {@code GOLDEN_REQUIRED=true}), as in the CI job {@code golden-set}, where a missing compiler fails it.
 */
class GoldenSetIT {

    static final Path DATA = CarddemoPaths.find("app/data");
    static final Path GOLDEN = CarddemoPaths.find("modernization/verification/src/test/resources/golden");
    static final Path TARGET = CarddemoPaths.find("modernization/verification").resolve("target/golden");
    static final String JAVA = ProcessHandle.current().info().command().orElse("java");

    /** A KSDS: its line-sequential source under app/data/ASCII (null: empty), LRECL and key position. */
    record Ksds(String dd, String name, String asciiFile, int lrecl, int keyOffset, int keyLength, int altOffset,
                int altLength, Path source, boolean fixed) {

        Ksds(String dd, String name, String asciiFile, int lrecl, int keyOffset, int keyLength) {
            this(dd, name, asciiFile, lrecl, keyOffset, keyLength, -1, 0);
        }

        Ksds(String dd, String name, String asciiFile, int lrecl, int keyOffset, int keyLength, int altOffset,
             int altLength) {
            this(dd, name, asciiFile, lrecl, keyOffset, keyLength, altOffset, altLength, null, false);
        }

        /**
         * An input KSDS loaded from {@code source} on both sides (line sequential, or RECFM=F when {@code fixed}):
         * the COBOL program reads it as an indexed file, the Java job gets the file itself. It is not part of the
         * s3.3/s3.4 data, so its state is not unloaded.
         */
        static Ksds input(String dd, Path source, boolean fixed, int lrecl, int keyOffset, int keyLength) {
            return new Ksds(dd, dd, null, lrecl, keyOffset, keyLength, -1, 0, source, fixed);
        }
    }

    /** Builds the job's input data in a copy of app/data/ASCII before line edits apply (e.g. a GnuCOBOL pre-step). */
    @FunctionalInterface
    interface DataStep {
        void prepare(Path ascii, Path work) throws Exception;
    }

    /** Output DD {@code SYSOUT}: the COBOL program's DISPLAY output (stdout) and the Java job's SYSOUT file. */
    static final String SYSOUT = "SYSOUT";

    /**
     * One batch program of the golden set: COBOL sources (main program first, then shims), the KSDS it reads or
     * updates, its sequential output DDs, and the Java job's extra arguments; optionally a {@link DataStep} that builds
     * the input data and the domain services the Java job calls (started from their jars for the run).
     */
    record GoldenJob(String name, String job, List<Path> sources, List<Ksds> ksds, List<String> outputs,
                     List<String> javaArgs, Map<String, UnaryOperator<String>> edits, List<Ksds> indexedOutputs,
                     List<SeqInput> inputs, Set<String> updated, int returnCode, DataStep prepare,
                     List<String> services, boolean staged, Extras extras) {

        GoldenJob(String name, String job, List<Path> sources, List<Ksds> ksds, List<String> outputs,
                  List<String> javaArgs, Map<String, UnaryOperator<String>> edits) {
            this(name, job, sources, ksds, outputs, javaArgs, edits, List.of(), List.of(), Set.of(), 0, null,
                    List.of(), false, Extras.NONE);
        }

        GoldenJob(String job, List<Path> sources, List<Ksds> ksds, List<String> outputs, List<String> javaArgs) {
            this(job, job, sources, ksds, outputs, javaArgs, Map.of(), List.of(), List.of(), Set.of(), 0, null,
                    List.of(), false, Extras.NONE);
        }

        /**
         * A job that also reads sequential input DDs, writes or updates the KSDS named in {@code updated} (OPEN
         * OUTPUT / I-O), and ends with {@code returnCode} on the sample data.
         */
        GoldenJob(String job, List<Path> sources, List<Ksds> ksds, List<String> outputs, List<String> javaArgs,
                  List<SeqInput> inputs, Set<String> updated, int returnCode) {
            this(job, job, sources, ksds, outputs, javaArgs, Map.of(), List.of(), inputs, updated, returnCode, null,
                    List.of(), false, Extras.NONE);
        }

        /**
         * The job posts through these domain services (started from their jars for the run, architecture.md §5 C2):
         * its inputs are staged by data-loader, its KSDS are the services' tables, unloaded after the run with
         * {@code --unload-outputs}.
         */
        GoldenJob withServices(String... names) {
            return new GoldenJob(name, job, sources, ksds, outputs, javaArgs, edits, indexedOutputs, inputs, updated,
                    returnCode, prepare, List.of(names), true, extras);
        }

        GoldenJob(String name, String job, List<Path> sources, List<Ksds> ksds, List<String> outputs,
                  List<String> javaArgs, Map<String, UnaryOperator<String>> edits, Extras extras) {
            this(name, job, sources, ksds, outputs, javaArgs, edits, List.of(), List.of(), Set.of(), 0, null,
                    List.of(), false, extras);
        }

        /** The same job on app/data/ASCII with each named file's lines edited (both sides read the edited copy). */
        GoldenJob variant(String suffix, Map<String, UnaryOperator<String>> lineEdits) {
            return new GoldenJob(job + "-" + suffix, job, sources, ksds, outputs, javaArgs, lineEdits, indexedOutputs,
                    inputs, updated, returnCode, prepare, services, staged, extras);
        }

        /**
         * Output DDs the COBOL program writes as an indexed file (a KSDS): unloaded in key order as RECFM=F, which
         * is what the Java job writes.
         */
        GoldenJob withIndexedOutputs(List<Ksds> indexed) {
            return new GoldenJob(name, job, sources, ksds, outputs, javaArgs, edits, indexed, inputs, updated,
                    returnCode, prepare, services, staged, extras);
        }

        /** Its input data built by {@code step}; the Java job also calls {@code domainServices} (KSDS still bound). */
        GoldenJob withData(DataStep step, List<String> domainServices) {
            return new GoldenJob(name, job, sources, ksds, outputs, javaArgs, edits, indexedOutputs, inputs, updated,
                    returnCode, step, domainServices, staged, extras);
        }

        List<Ksds> stateKsds() {
            return ksds.stream().filter(k -> k.source() == null).toList();
        }

        /** {@link #variant} ending with another return code. */
        GoldenJob variant(String suffix, Map<String, UnaryOperator<String>> lineEdits, int rc) {
            return new GoldenJob(job + "-" + suffix, job, sources, ksds, outputs, javaArgs, lineEdits, indexedOutputs,
                    inputs, updated, rc, prepare, services, staged, extras);
        }
    }

    /**
     * A sequential input DD (RECFM=F): its app/data/ASCII line-sequential source, each line padded to LRECL. Both
     * sides read the same fixed-length copy.
     */
    record SeqInput(String dd, String asciiFile, int lrecl) {
    }

    /**
     * Generated input DDs (s4.5): bound for the GnuCOBOL reference, the Java job or both. With a key length the
     * reference side is a GnuCOBOL indexed file loaded from the line-sequential content.
     */
    record Fixture(String dd, boolean reference, boolean java, FixtureContent content, int lrecl, int keyLength) {
    }

    @FunctionalInterface
    interface FixtureContent {
        byte[] build(Path data) throws IOException;
    }

    /**
     * A reference-only compile shim applied to a copy of an unmodified source: lines {@code first..last} (1-based)
     * become comments, and the build fails unless they still begin and end with the recorded text.
     */
    record SourcePatch(String source, int first, int last, String firstText, String lastText, String reason) {
    }

    /** Copybook shim directories, source patches and fixtures of a job (s4.5). */
    record Extras(List<Path> includes, List<SourcePatch> patches, List<Fixture> fixtures) {
        static final Extras NONE = new Extras(List.of(), List.of(), List.of());
    }

    static final List<Ksds> STATE = List.of(
            new Ksds("ACCTFILE", "ACCTDATA", "acctdata.txt", 300, 0, 11),
            new Ksds("TRANFILE", "TRANSACT", null, 350, 0, 16));

    static final GoldenJob READACCT = new GoldenJob("READACCT",
            List.of(GnuCobol.REPO.resolve("app/cbl/CBACT01C.cbl"), GnuCobol.SHIMS.resolve("COBDATFT.cbl"),
                    GnuCobol.SHIMS.resolve("CEE3ABD.c")),
            STATE, List.of("OUTFILE", "ARRYFILE", "VBRCFILE"), List.of());

    /**
     * The sample accounts all have a zero cycle debit, so 1300-POPUL-ACCT-RECORD always takes its MOVE. This variant
     * gives every third account a nonzero ACCT-CURR-CYC-DEBIT (+125.00 or -0.99) to cover the path that keeps the
     * previous record's OUT-ACCT-CURR-CYC-DEBIT.
     */
    static final GoldenJob READACCT_DEBIT = READACCT.variant("DEBIT", Map.of("acctdata.txt", new UnaryOperator<>() {
        private int line;

        @Override
        public String apply(String record) {
            int n = line++;
            String debit = n % 6 == 0 ? "00000001250{" : n % 6 == 3 ? "00000000099R" : null;
            return debit == null ? record : record.substring(0, 90) + debit + record.substring(102);
        }
    }));

    static final Path CEE3ABD = GnuCobol.SHIMS.resolve("CEE3ABD.c");

    /**
     * An output DD the Java job also REPROs into its table of record (CBIMPORT): the table, unloaded from PostgreSQL
     * after the run, must hold the COBOL output's records in key order, one per line.
     */
    record TableOutput(String dd, String asciiFile, int lrecl, int keyLength) {
        void reference(Path cobolOutput, Path unload) throws IOException {
            byte[] bytes = Files.readAllBytes(cobolOutput);
            List<byte[]> records = new ArrayList<>();
            for (int at = 0; at + lrecl <= bytes.length; at += lrecl) {
                records.add(java.util.Arrays.copyOfRange(bytes, at, at + lrecl));
            }
            records.sort((a, b) -> java.util.Arrays.compareUnsigned(a, 0, keyLength, b, 0, keyLength));
            java.io.ByteArrayOutputStream lines = new java.io.ByteArrayOutputStream();
            for (byte[] record : records) {
                lines.writeBytes(record);
                lines.write('\n');
            }
            Files.write(Files.createDirectories(unload.getParent()).resolve(unload.getFileName()), lines.toByteArray());
        }
    }

    static final Map<String, List<TableOutput>> TABLE_OUTPUTS = Map.of("CBIMPORT", List.of(
            new TableOutput("CUSTOUT", "custdata.txt", 500, 9),
            new TableOutput("ACCTOUT", "acctdata.txt", 300, 11),
            new TableOutput("XREFOUT", "cardxref.txt", 50, 16),
            new TableOutput("CARDOUT", "carddata.txt", 150, 16),
            new TableOutput("TRNXOUT", "transact.txt", 350, 16)));

    /** CBIMPORT loads a new branch's tables: they start empty, so every imported key is inserted. */
    static final Map<String, UnaryOperator<String>> EMPTY_IMPORT_TABLES = Map.of(
            "custdata.txt", line -> null, "acctdata.txt", line -> null,
            "cardxref.txt", line -> null, "carddata.txt", line -> null);
    static final List<String> FROZEN_CLOCK = List.of("--param=CURRENT-DATE=2022-07-18T00:00");

    /**
     * A sample file of app/data/ASCII as an input KSDS on both sides. The s4.6 readers and CBEXPORT only read their
     * KSDS DDs, so they get the sample itself rather than its database round trip (which drops CARD-CVV-CD, rule V).
     */
    static Ksds sample(String dd, String asciiFile, int lrecl, int keyLength) {
        return Ksds.input(dd, DATA.resolve("ASCII").resolve(asciiFile), false, lrecl, 0, keyLength);
    }

    /** s4.6 KSDS listings: SYSOUT holds every record DISPLAYed in key order. */
    static final GoldenJob READCARD = new GoldenJob("READCARD",
            List.of(GnuCobol.REPO.resolve("app/cbl/CBACT02C.cbl"), CEE3ABD),
            List.of(sample("CARDFILE", "carddata.txt", 150, 16)), List.of(SYSOUT), List.of());
    static final GoldenJob READXREF = new GoldenJob("READXREF",
            List.of(GnuCobol.REPO.resolve("app/cbl/CBACT03C.cbl"), CEE3ABD),
            List.of(sample("XREFFILE", "cardxref.txt", 50, 16)), List.of(SYSOUT), List.of());
    static final GoldenJob READCUST = new GoldenJob("READCUST",
            List.of(GnuCobol.REPO.resolve("app/cbl/CBCUS01C.cbl"), CEE3ABD),
            List.of(sample("CUSTFILE", "custdata.txt", 500, 9)), List.of(SYSOUT), List.of());

    /**
     * s4.6 CBEXPORT (with the EXPFILE key shim). Java reads the four master KSDS from PostgreSQL (the s3.4 unload),
     * so its card records carry CVV 000 (d-cvv-storage); COBOL reads the samples. TRANSACT has no sample file, so the
     * DALYTRAN sample (the same 350-byte TRAN-RECORD layout) is the transaction KSDS on both sides, covering
     * 5000-EXPORT-TRANSACTIONS.
     */
    static final GoldenJob CBEXPORT = new GoldenJob("CBEXPORT",
            List.of(GnuCobol.REPO.resolve("app/cbl/CBEXPORT.cbl"), CEE3ABD),
            List.of(new Ksds("CUSTFILE", "CUSTDATA", "custdata.txt", 500, 0, 9),
                    new Ksds("ACCTFILE", "ACCTDATA", "acctdata.txt", 300, 0, 11),
                    new Ksds("XREFFILE", "CARDXREF", "cardxref.txt", 50, 0, 16),
                    sample("TRANSACT", "dailytran.txt", 350, 16),
                    new Ksds("CARDFILE", "CARDDATA", "carddata.txt", 150, 0, 16)),
            List.of(SYSOUT), FROZEN_CLOCK)
            .withIndexedOutputs(List.of(Ksds.input("EXPFILE", null, true, 500, 27, 4)));

    /**
     * POSTTRAN STEP15 (CBTRN02C): DALYTRAN in, XREFFILE read, ACCTFILE and TCATBALF updated (OPEN I-O), TRANFILE
     * written (OPEN OUTPUT), DALYREJS out. FUNCTION CURRENT-DATE is fixed on both sides (COB_CURRENT_DATE). The Java
     * job reads DALYTRAN from batch.dalytran_input and posts through account-service and transaction-service; their
     * tables are unloaded after the run and compared with GnuCOBOL's KSDS.
     */
    static final GoldenJob POSTTRAN = new GoldenJob("POSTTRAN",
            List.of(GnuCobol.REPO.resolve("app/cbl/CBTRN02C.cbl"), GnuCobol.SHIMS.resolve("CEE3ABD.c")),
            List.of(new Ksds("XREFFILE", "CARDXREF", "cardxref.txt", 50, 0, 16),
                    new Ksds("ACCTFILE", "ACCTDATA", "acctdata.txt", 300, 0, 11),
                    new Ksds("TCATBALF", "TCATBALF", "tcatbal.txt", 50, 0, 17),
                    new Ksds("TRANFILE", "TRANSACT", null, 350, 0, 16)),
            List.of("DALYREJS"), List.of("--param=CURRENT-DATE=2022-07-18T00:00:00"),
            List.of(new SeqInput("DALYTRAN", "dailytran.txt", 350)), Set.of("ACCTFILE", "TCATBALF", "TRANFILE"), 4)
            .withServices("account", "transaction");

    /**
     * Every CBTRN02C reject path on edited samples: the first DALYTRAN record has an unknown card (100), the first
     * XREF record points at no account (101 for each DALYTRAN on that card), record 2 is dated after its account's
     * expiration (103), record 3 posts first to a new TCATBALF key (created before any is read), record 4 is over
     * the limit only (102), record 5 is over the limit and expired (103 overwrites 102).
     */
    static final Map<String, UnaryOperator<String>> REJECT_PATHS = Map.of(
            "dailytran.txt", byKey(0, 16, Map.of(
                    "0000000000683580", r -> splice(r, 262, "9999999999999999"),
                    "0000000001774260", r -> splice(r, 278, "2099-01-01"),
                    "0000000006292564", r -> splice(r, 18, "9999"),
                    "0000000009101861", r -> splice(r, 132, "9999999999I"),
                    "0000000010142252", r -> splice(splice(r, 132, "9999999999I"), 278, "2099-01-01"))),
            "cardxref.txt", byKey(0, 16, Map.of("0500024453765740", r -> splice(r, 25, "99999999999"))));

    static final GoldenJob POSTTRAN_REJECTS = POSTTRAN.variant("REJECTS", REJECT_PATHS);

    /**
     * High-order truncation (no ON SIZE ERROR): every ACCT-CURR-BAL is S9(10)V99 +9999999999.99 and every
     * TRAN-CAT-BAL S9(9)V99 +999999999.99, so each credit posted to them wraps.
     */
    static final GoldenJob POSTTRAN_OVERFLOW = POSTTRAN.variant("OVERFLOW", Map.of(
            "acctdata.txt", r -> splice(r, 12, "99999999999I"),
            "tcatbal.txt", r -> splice(r, 17, "9999999999I")));

    /** CBTRN01C (no JCL member): DALYTRAN in, CUSTFILE/XREFFILE/CARDFILE/ACCTFILE/TRANFILE opened INPUT. */
    static final List<Ksds> CBTRN01C_KSDS = List.of(new Ksds("CUSTFILE", "CUSTDATA", "custdata.txt", 500, 0, 9),
            new Ksds("XREFFILE", "CARDXREF", "cardxref.txt", 50, 0, 16),
            new Ksds("CARDFILE", "CARDDATA", "carddata.txt", 150, 0, 16),
            new Ksds("ACCTFILE", "ACCTDATA", "acctdata.txt", 300, 0, 11),
            new Ksds("TRANFILE", "TRANSACT", null, 350, 0, 16));

    /**
     * INTCALC (CBACT04C) after POSTTRAN, as the ticket's acceptance and the goldenChain order it (POSTTRAN, TRANBKP,
     * INTCALC): {@link #postTran} runs CBTRN02C under GnuCOBOL on the sample DALYTRAN, and its ACCTDATA and TCATBALF
     * become both sides' input (the samples' category balances are all zero). XREFFILE is read by its alternate key
     * XREF-ACCT-ID. Account rewrites go through account-service (ADR-0004); interest rows go to TRANSACT (SYSTRAN).
     * The sample accounts have a blank ACCT-GROUP-ID, so every rate comes from the DEFAULT group, and the type 03 rows
     * POSTTRAN adds have a zero DEFAULT rate (no transaction).
     */
    static final GoldenJob INTCALC = new GoldenJob("INTCALC",
            List.of(GnuCobol.SHIMS.resolve("INTCALC.cbl"), GnuCobol.REPO.resolve("app/cbl/CBACT04C.cbl"),
                    GnuCobol.SHIMS.resolve("CEE3ABD.c")),
            List.of(new Ksds("TCATBALF", "TCATBALF", "tcatbal.txt", 50, 0, 17),
                    new Ksds("XREFFILE", "CARDXREF", "cardxref.txt", 50, 0, 16, 25, 11),
                    new Ksds("ACCTFILE", "ACCTDATA", "acctdata.txt", 300, 0, 11),
                    new Ksds("DISCGRP", "DISCGRP", "discgrp.txt", 50, 0, 16)),
            List.of("TRANSACT"), List.of("--parm=2022071800", "--param=RUN-TIMESTAMP=2022-07-18T00:00"))
            .withData(GoldenSetIT::postTran, List.of("account"));

    /**
     * Own-group and zero-rate cases: every third account gets ACCT-GROUP-ID A000000000 (its own DISCGRP rows), the
     * next ZEROAPR (rate 0: no transaction, yet the account is still rewritten with its cycle totals reset), the rest
     * stay blank (DEFAULT).
     */
    static final GoldenJob INTCALC_GROUPS = INTCALC.variant("GROUPS", Map.of("acctdata.txt", new UnaryOperator<>() {
        private int line;

        @Override
        public String apply(String record) {
            int n = line++;
            String group = n % 3 == 0 ? "A000000000" : n % 3 == 1 ? "ZEROAPR   " : null;
            return group == null ? record : record.substring(0, 112) + group + record.substring(122);
        }
    }));

    /** Zero-balance case: every other category balance is zero, so its transaction carries a zero amount. */
    static final GoldenJob INTCALC_ZEROBAL = INTCALC.variant("ZEROBAL", Map.of("tcatbal.txt", new UnaryOperator<>() {
        private int line;

        @Override
        public String apply(String record) {
            return line++ % 2 == 0 ? record.substring(0, 17) + "0000000000{" + record.substring(28) : record;
        }
    }));

    /**
     * Read-only KSDS lookups (opened INPUT) as fixtures rather than {@link Ksds}: the sample file is the Java job's DD
     * and the reference's indexed file, the Java job must leave it unchanged, and no unload is compared (GnuCOBOL's
     * unload pads the short sample lines to LRECL, so it would only compare the harness with itself).
     */
    static Fixture lookup(String dd, String asciiFile, int lrecl, int keyLength) {
        return new Fixture(dd, true, true, data -> Files.readAllBytes(data.resolve("ASCII").resolve(asciiFile)), lrecl,
                keyLength);
    }

    /**
     * s4.5 TRANREPT (STEP05R SORT, CBTRN03C): TRANSACT from dailytran.txt, every tenth record posted on the frozen
     * 2022-07-18, so the JCL window 2022-01-01..2022-07-06 (SORT INCLUDE and DATEPARM alike) drops it.
     */
    static GoldenJob tranrept(String name, IntFunction<String> procDate, String parmStart, String parmEnd) {
        String start = "2022-01-01";
        String end = "2022-07-06";
        return new GoldenJob(name, "TRANREPT",
                List.of(GnuCobol.REPO.resolve("app/cbl/CBTRN03C.cbl"), GnuCobol.SHIMS.resolve("CEE3ABD.c")),
                List.of(), List.of("TRANREPT"), List.of(), Map.of(), new Extras(List.of(), List.of(), List.of(
                        lookup("CARDXREF", "cardxref.txt", 50, 16),
                        lookup("TRANTYPE", "trantype.txt", 60, 2),
                        lookup("TRANCATG", "trancatg.txt", 60, 6),
                        new Fixture("TRANSACT", false, true,
                                data -> ReportFixtures.lineSequential(ReportFixtures.transact(data, procDate)), 350, 0),
                        new Fixture("TRANFILE", true, false, data -> ReportFixtures.tranreptSort(
                                ReportFixtures.transact(data, procDate), start, end), 350, 0),
                        new Fixture("DATEPARM", true, true, data -> ReportFixtures.dateParm(parmStart, parmEnd), 80,
                                0))));
    }

    static final GoldenJob TRANREPT = tranrept("TRANREPT", ReportFixtures::postedDate, "2022-01-01", "2022-07-06");

    /**
     * DATEPARM narrower than the SORT window: the first card-ordered record outside it hits CBTRN03C's
     * {@code NEXT SENTENCE}, which leaves the read loop, so the report stops there without page or grand totals.
     */
    static final GoldenJob TRANREPT_DATEPARM = tranrept("TRANREPT-DATEPARM", ReportFixtures::spreadDate,
            "2022-06-01", "2022-06-20");

    /**
     * s4.5 CREASTMT (STEP010 SORT, STEP020 REPRO, CBSTM03A + CBSTM03B): the reference reads TRXFL.VSAM.KSDS built by
     * re-doing STEP010/STEP020 from the same TRANSACT. Reference-only shims: CUSTREC.cpy with its tab indentation
     * expanded (src/test/cobol/cpy), and the z/OS TIOT walk of the first paragraph commented out (it only DISPLAYs
     * DD names through PSA/TCB/TIOT control blocks, which do not exist under GnuCOBOL).
     */
    static final GoldenJob CREASTMT = new GoldenJob("CREASTMT", "CREASTMT",
            List.of(GnuCobol.REPO.resolve("app/cbl/CBSTM03A.CBL"), GnuCobol.REPO.resolve("app/cbl/CBSTM03B.CBL"),
                    GnuCobol.SHIMS.resolve("CEE3ABD.c")),
            List.of(), List.of("STMTFILE", "HTMLFILE"), List.of(), Map.of(),
            new Extras(List.of(GnuCobol.SHIMS.resolve("cpy")),
                    List.of(new SourcePatch("app/cbl/CBSTM03A.CBL", 266, 291, "SET ADDRESS OF PSA-BLOCK", "END-IF.",
                            "TIOT walk (z/OS control blocks)")),
                    List.of(lookup("XREFFILE", "cardxref.txt", 50, 16),
                            lookup("CUSTFILE", "custdata.txt", 500, 9),
                            lookup("ACCTFILE", "acctdata.txt", 300, 11),
                            new Fixture("TRANSACT", false, true, data -> ReportFixtures.lineSequential(
                                    ReportFixtures.transact(data, ReportFixtures::postedDate)), 350, 0),
                            new Fixture("TRNXFILE", true, false, data -> ReportFixtures.creastmtSort(
                                    ReportFixtures.transact(data, ReportFixtures::postedDate)), 350, 32))));

    /**
     * s4.5 PRTCATBL (STEP05R REPRO, STEP10R SORT/OUTREC): STEP10R is DFSORT only, so the reference is
     * src/test/cobol/PRTCATBL.cbl, a COBOL SORT re-doing the JCL's SORT FIELDS and OUTREC (41 bytes into LRECL 40).
     */
    static final GoldenJob PRTCATBL = new GoldenJob("PRTCATBL", "PRTCATBL",
            List.of(GnuCobol.SHIMS.resolve("PRTCATBL.cbl")), List.of(), List.of("SORTOUT"), List.of(), Map.of(),
            new Extras(List.of(), List.of(), List.of(
                    new Fixture("TCATBALF", false, true, ReportFixtures::tcatbal, 50, 0),
                    new Fixture("SORTIN", true, false, ReportFixtures::tcatbal, 50, 0))));

    static final Map<String, String> ENV = new HashMap<>();

    @BeforeAll
    static void requireGnuCobol() {
        boolean required = Boolean.getBoolean("golden.required")
                || "true".equalsIgnoreCase(System.getenv("GOLDEN_REQUIRED"));
        if (required) {
            assertThat(GnuCobol.available()).as("cobc (GnuCOBOL 3.1) on the PATH: golden.required is set").isTrue();
        } else {
            Assumptions.assumeTrue(GnuCobol.available(), "cobc not on the PATH: golden-set harness skipped");
        }
        String url = CarddemoPostgres.container().getJdbcUrl();
        ENV.put("CARDDEMO_DB_URL", url);
        for (String service : CarddemoPostgres.SERVICES) {
            // set both, so a host's own *_DB_USER cannot point the loader at a role the test database lacks
            ENV.put(service.toUpperCase(Locale.ROOT) + "_DB_USER", CarddemoPostgres.username(service));
            ENV.put(service.toUpperCase(Locale.ROOT) + "_DB_PASSWORD", CarddemoPostgres.password(service));
            Path migrations = CarddemoPaths.find("modernization/" + service + "-service/src/main/resources/db/migration");
            Flyway.configure()
                    .dataSource(url, CarddemoPostgres.username(service), CarddemoPostgres.password(service))
                    .schemas(service).defaultSchema(service).createSchemas(false)
                    .locations("filesystem:" + migrations)
                    .load().migrate();
        }
    }

    @Test
    void readacctMatchesCbact01cUnderGnuCobol() throws Exception {
        String report = goldenSet(READACCT);

        assertThat(report).contains("g-harness OK: 5 datasets").doesNotContain("MISMATCH");
    }

    @Test
    void readacctMatchesCbact01cWithNonzeroCycleDebits() throws Exception {
        String report = goldenSet(READACCT_DEBIT);

        assertThat(report).contains("g-harness OK: 5 datasets").doesNotContain("MISMATCH");
    }

    @Test
    void posttranMatchesCbtrn02cUnderGnuCobol() throws Exception {
        String report = goldenSet(POSTTRAN);

        assertThat(report).contains("g-harness OK: 4 datasets").doesNotContain("MISMATCH");
    }

    @Test
    void posttranRejectPathsMatchCbtrn02c() throws Exception {
        String report = goldenSet(POSTTRAN_REJECTS);

        assertThat(report).contains("g-harness OK: 4 datasets").doesNotContain("MISMATCH");
        byte[] rejects = Files.readAllBytes(TARGET.resolve("POSTTRAN-REJECTS/reference/DALYREJS"));
        Set<String> codes = new java.util.TreeSet<>();
        for (int i = 0; i < rejects.length; i += 430) {
            codes.add(new String(rejects, i + 350, 4, StandardCharsets.ISO_8859_1));
        }
        assertThat(codes).as("every CBTRN02C reject reason is exercised").containsExactly("0100", "0101", "0102",
                "0103");
    }

    @Test
    void posttranHighOrderTruncationMatchesCbtrn02c() throws Exception {
        String report = goldenSet(POSTTRAN_OVERFLOW);

        assertThat(report).contains("g-harness OK: 4 datasets").doesNotContain("MISMATCH");
    }

    @Test
    void posttranRestartAndReplayPostNothingTwice() throws Exception {
        String report = goldenSet(POSTTRAN.variant("RESTART", REJECT_PATHS), true);

        assertThat(report).contains("g-harness OK: 4 datasets").doesNotContain("MISMATCH");
    }

    /**
     * Two business days (s4.3): day 1 is the sample DALYTRAN, day 2 the same records under new TRAN-IDs, staged with
     * {@code data-loader --dataset=DALYTRAN.PS} next to day 1. Each new POSTTRAN instance posts the latest staging no
     * instance completed: balances, TCATBALF and TRANSACT accumulate, and day 1 is not posted again. A rerun of a
     * completed staging, a CODEPAGE other than the staging's, and a TRAN-ID repeated within one DALYTRAN (CBTRN02C
     * {@code 2900-WRITE-TRANSACTION-FILE}, status 22) abend, and the repeated record changes nothing.
     */
    @Test
    void posttranPostsTwoBusinessDaysAndAbendsOnARepeatedTranId() throws Exception {
        Path root = TARGET.resolve("POSTTRAN-TWO-DAYS");
        deleteTree(root);
        Path work = Files.createDirectories(root.resolve("work"));
        Path samples = DATA.resolve("ASCII/dailytran.txt");
        dataLoader("--source=ASCII", "--replace", "--data-dir=" + DATA);
        long day1 = latestStaging();
        Path day2Data = editedData(root.resolve("day2"),
                Map.of("dailytran.txt", r -> r.isEmpty() ? r : "2" + r.substring(1)), null);
        Map<String, String> env = batchEnv(work);
        List<Process> started = new ArrayList<>();
        try {
            startServices(List.of("account", "transaction"), root, started, env);

            GnuCobol.Run run = postTranDay(env, work, root, "1", "2022-07-18");
            assertThat(run.exitCode()).as("day 1:\n" + tail(run.output())).isEqualTo(4);
            long staged1 = count("batch", "select count(*) from batch.dalytran_input where job_instance_id = " + day1);
            long posted1 = staged1 - Files.size(root.resolve("DALYREJS.1")) / 430;
            assertThat(count("transaction", "select count(*) from transaction.transactions")).isEqualTo(posted1);
            String day1Rows = transactRows("tran_id not like '2%'");
            long bal1 = cents("account", "curr_bal", "account.accounts");
            long cyc1 = cents("account", "curr_cyc_credit + curr_cyc_debit", "account.accounts");
            long cat1 = cents("transaction", "balance", "transaction.tran_cat_balances");

            dataLoader("--source=ASCII", "--dataset=DALYTRAN.PS", "--data-dir=" + day2Data);
            long day2 = latestStaging();
            assertThat(day2).as("day 2 is a new staging instance").isNotEqualTo(day1);
            run = postTranDay(env, work, root, "2", "2022-07-19");
            assertThat(run.exitCode()).as("day 2:\n" + tail(run.output())).isIn(0, 4);
            long staged2 = count("batch", "select count(*) from batch.dalytran_input where job_instance_id = " + day2);
            long posted2 = staged2 - Files.size(root.resolve("DALYREJS.2")) / 430;
            assertThat(posted2).isPositive();
            assertThat(count("transaction", "select count(*) from transaction.transactions where tran_id like '2%'"))
                    .isEqualTo(posted2);
            assertThat(count("transaction", "select count(*) from transaction.posting_outbox"))
                    .isEqualTo(posted1 + posted2);
            assertThat(count("account", "select count(*) from account.account_postings")).isEqualTo(posted1 + posted2);
            assertThat(transactRows("tran_id not like '2%'")).as("day 1 is not posted again").isEqualTo(day1Rows);
            long amt2 = cents("transaction", "amt", "transaction.transactions where tran_id like '2%'");
            assertThat(cents("account", "curr_bal", "account.accounts") - bal1).as("ACCT-CURR-BAL accumulates")
                    .isEqualTo(amt2);
            assertThat(cents("account", "curr_cyc_credit + curr_cyc_debit", "account.accounts") - cyc1)
                    .as("cycle credit/debit accumulate").isEqualTo(amt2);
            assertThat(cents("transaction", "balance", "transaction.tran_cat_balances") - cat1)
                    .as("TRAN-CAT-BAL accumulates").isEqualTo(amt2);

            String after2 = postingState();
            run = postTranDay(env, work, root, "2", "2022-07-19");
            assertThat(run.exitCode()).as("the completed day 2 instance is not run again").isNotIn(0, 4);
            run = postTranDay(env, work, root, "1-AGAIN", "2022-07-18", "--param=DALYTRAN-INSTANCE=" + day1);
            assertThat(run.exitCode()).as("day 1 was posted by a completed instance:\n" + tail(run.output()))
                    .isNotIn(0, 4);
            assertThat(run.output()).contains("was already posted by POSTTRAN job instance");
            run = postTranDay(env, work, root, "NOTHING", "2022-07-20");
            assertThat(run.exitCode()).as("no staging is left to post").isNotIn(0, 4);
            assertThat(postingState()).as("refused runs post nothing").isEqualTo(after2);

            // the day-1 posting whose account has the most room left, so the repeat passes 1500-VALIDATE-TRAN again
            Map<Long, BigDecimal> room = new HashMap<>();
            for (List<String> a : rows("account", "select acct_id, credit_limit - (curr_cyc_credit - curr_cyc_debit) "
                    + "from account.accounts")) {
                room.put(Long.parseLong(a.get(0)), new BigDecimal(a.get(1)));
            }
            String first = rows("transaction", "select tran_id, acct_id, amt from transaction.posting_outbox "
                    + "where tran_id not like '2%'").stream()
                    .max(java.util.Comparator.comparing((List<String> t) -> room.get(Long.parseLong(t.get(1)))
                            .subtract(new BigDecimal(t.get(2))))).orElseThrow().get(0);
            String line = Files.readAllLines(samples, StandardCharsets.ISO_8859_1).stream()
                    .filter(l -> l.startsWith(first)).findFirst().orElseThrow().replace("\r", "");
            String repeated = "3" + line.substring(1);
            Path day3Data = editedData(root.resolve("day3"), Map.of(), null);
            Files.write(day3Data.resolve("ASCII/dailytran.txt"), List.of(repeated, repeated),
                    StandardCharsets.ISO_8859_1);
            dataLoader("--source=ASCII", "--dataset=DALYTRAN.PS", "--data-dir=" + day3Data);
            run = postTranDay(env, work, root, "3-EBCDIC", "2022-07-20", "--param=CODEPAGE=EBCDIC");
            assertThat(run.exitCode()).as("CODEPAGE other than the staging's:\n" + tail(run.output()))
                    .isNotIn(0, 4);
            assertThat(postingState()).as("the code page is checked before posting").isEqualTo(after2);

            // a staging claimed by another (failed) instance is finished by restarting that instance, not taken over
            long day3 = latestStaging();
            execute("batch", "UPDATE batch.dalytran_staging SET posttran_job_instance_id = -1 WHERE job_instance_id = "
                    + day3);
            run = postTranDay(env, work, root, "3-CLAIMED", "2022-07-20", "--param=DALYTRAN-INSTANCE=" + day3);
            assertThat(run.exitCode()).as("claimed by another instance:\n" + tail(run.output())).isNotIn(0, 4);
            assertThat(run.output()).contains("is claimed by POSTTRAN job instance -1");
            execute("batch", "UPDATE batch.dalytran_staging SET posttran_job_instance_id = NULL WHERE job_instance_id = "
                    + day3);
            assertThat(postingState()).isEqualTo(after2);

            long bal3 = cents("account", "curr_bal", "account.accounts");
            long cat3 = cents("transaction", "balance", "transaction.tran_cat_balances");
            run = postTranDay(env, work, root, "3", "2022-07-20");
            assertThat(run.exitCode()).as("TRAN-ID repeated within DALYTRAN:\n" + tail(run.output())).isNotIn(0, 4);
            assertThat(run.output()).contains("2900-WRITE-TRANSACTION-FILE");
            String id = repeated.substring(0, 16);
            assertThat(count("transaction", "select count(*) from transaction.transactions where tran_id = '" + id
                    + "'")).as("the first record is posted").isOne();
            long amt = cents("transaction", "amt", "transaction.transactions where tran_id = '" + id + "'");
            assertThat(cents("account", "curr_bal", "account.accounts") - bal3).as("the repeat changes nothing")
                    .isEqualTo(amt);
            assertThat(cents("transaction", "balance", "transaction.tran_cat_balances") - cat3).isEqualTo(amt);
        } finally {
            stopAll(started);
        }
    }

    private static GnuCobol.Run postTranDay(Map<String, String> env, Path work, Path root, String day, String date,
                                            String... args) throws Exception {
        List<String> command = new ArrayList<>(List.of(JAVA, "-jar", jar("batch-service").toString(),
                "--job=POSTTRAN", "--param=GOLDEN=TWO-DAYS-" + day, "--param=CURRENT-DATE=" + date + "T00:00:00",
                "--dd=DALYREJS=" + root.resolve("DALYREJS." + day)));
        command.addAll(List.of(args));
        GnuCobol.Run run = GnuCobol.exec(command, env, null, work);
        Files.writeString(root.resolve("java-" + day + ".log"), run.output(), StandardCharsets.UTF_8);
        return run;
    }

    private static long latestStaging() throws Exception {
        return count("batch", "select job_instance_id from batch.dalytran_staging "
                + "order by loaded_at desc, job_instance_id desc limit 1");
    }

    private static long cents(String service, String expression, String from) throws Exception {
        return count(service, "select (coalesce(sum(" + expression + "), 0) * 100)::bigint from " + from);
    }

    private static String transactRows(String where) throws Exception {
        return scalar("transaction", "select md5(string_agg(tran_id || proc_ts || amt, ',' order by tran_id)) "
                + "from transaction.transactions where " + where);
    }

    private static String postingState() throws Exception {
        return transactRows("true") + scalar("transaction", "select count(*) || ':' || coalesce(sum(balance), 0) "
                + "|| ':' || (select count(*) from transaction.posting_outbox) from transaction.tran_cat_balances")
                + scalar("account", "select coalesce(sum(curr_bal), 0) || ':' || coalesce(sum(curr_cyc_credit), 0) "
                + "|| ':' || coalesce(sum(curr_cyc_debit), 0) || ':' || (select count(*) from account.account_postings)"
                + " from account.accounts");
    }

    @Test
    void cbtrn01cSysoutMatchesUnderGnuCobol() throws Exception {
        assertThat(cbtrn01c("CBTRN01C", Map.of())).anyMatch(l -> l.equals("SUCCESSFUL READ OF ACCOUNT FILE"));
    }

    @Test
    void cbtrn01cRejectPathsSysoutMatchesUnderGnuCobol() throws Exception {
        assertThat(cbtrn01c("CBTRN01C-REJECTS", REJECT_PATHS))
                .anyMatch(l -> l.startsWith("CARD NUMBER 9999999999999999 COULD NOT BE VERIFIED"))
                .anyMatch(l -> l.equals("ACCOUNT 99999999999 NOT FOUND"))
                .anyMatch(l -> l.equals("INVALID ACCOUNT NUMBER FOUND"));
    }

    /** CBTRN01C writes only SYSOUT: GnuCOBOL's DISPLAY lines and the Java job's SYSOUT DD must be identical. */
    private static List<String> cbtrn01c(String name, Map<String, UnaryOperator<String>> edits) throws Exception {
        Path root = TARGET.resolve(name);
        deleteTree(root);
        Path data = edits.isEmpty() ? DATA : editedData(root.resolve("app"), edits, null);
        Path work = Files.createDirectories(root.resolve("work"));
        Path dalytran = fixedLength(data.resolve("ASCII/dailytran.txt"), work.resolve("DALYTRAN.fb"), 350);
        Path exe = GnuCobol.compile(work, "CBTRN01C", List.of(GnuCobol.REPO.resolve("app/cbl/CBTRN01C.cbl"),
                GnuCobol.SHIMS.resolve("CEE3ABD.c")));
        Map<String, Path> dds = new LinkedHashMap<>(Map.of("DALYTRAN", dalytran));
        for (Ksds k : CBTRN01C_KSDS) {
            Path source = k.asciiFile() == null ? Files.createFile(work.resolve(k.name() + ".empty"))
                    : data.resolve("ASCII").resolve(k.asciiFile());
            Path ksds = work.resolve(k.name() + ".ksds");
            GnuCobol.loadKsds(work, k.name(), source, ksds, k.lrecl(), k.keyOffset(), k.keyLength());
            dds.put(k.dd(), ksds);
        }
        GnuCobol.Run cobol = GnuCobol.run(exe, dds, null);
        Files.writeString(root.resolve("reference.sysout"), cobol.output(), StandardCharsets.ISO_8859_1);
        assertThat(cobol.exitCode()).as("GnuCOBOL CBTRN01C RC:\n" + tail(cobol.output())).isZero();

        dataLoader("--source=ASCII", "--replace", "--data-dir=" + data);
        Path input = root.resolve("java-input");
        dataLoader("--source=ASCII", "--data-dir=" + data, "--unload=" + input);
        Path sysout = root.resolve("java.sysout");
        List<String> batch = new ArrayList<>(List.of(JAVA, "-jar", jar("batch-service").toString(),
                "--job=CBTRN01C", "--param=GOLDEN=" + name, "--dd=DALYTRAN=" + dalytran, "--dd=SYSOUT=" + sysout));
        for (Ksds k : CBTRN01C_KSDS) {
            if (k.asciiFile() != null) {
                batch.add("--dd=" + k.dd() + "=" + input.resolve("ASCII").resolve(asciiName(k)));
            } else {
                Path empty = Files.write(root.resolve(k.name() + ".empty"), new byte[0]);
                batch.add("--dd=" + k.dd() + "=" + empty);
            }
        }
        GnuCobol.Run javaRun = GnuCobol.exec(batch, Map.of(
                "SPRING_DATASOURCE_URL", ENV.get("CARDDEMO_DB_URL"),
                "SPRING_DATASOURCE_USERNAME", CarddemoPostgres.username("batch"),
                "SPRING_DATASOURCE_PASSWORD", CarddemoPostgres.password("batch"),
                "CARDDEMO_BATCH_DATASETS_ROOT", work.resolve("datasets").toString()), null, work);
        Files.writeString(root.resolve("java.log"), javaRun.output(), StandardCharsets.UTF_8);
        assertThat(javaRun.exitCode()).as("Java CBTRN01C RC:\n" + tail(javaRun.output())).isZero();

        List<String> expected = cobol.output().lines().toList();
        assertThat(Files.readAllLines(sysout, StandardCharsets.ISO_8859_1)).as("CBTRN01C SYSOUT")
                .containsExactlyElementsOf(expected);
        return expected;
    }

    @Test
    void readcardMatchesCbact02cUnderGnuCobol() throws Exception {
        assertThat(goldenSet(READCARD)).contains("g-harness OK: 1 datasets").doesNotContain("MISMATCH");
    }

    @Test
    void readxrefMatchesCbact03cUnderGnuCobol() throws Exception {
        assertThat(goldenSet(READXREF)).contains("g-harness OK: 1 datasets").doesNotContain("MISMATCH");
    }

    @Test
    void readcustMatchesCbcus01cUnderGnuCobol() throws Exception {
        assertThat(goldenSet(READCUST)).contains("g-harness OK: 1 datasets").doesNotContain("MISMATCH");
    }

    @Test
    void cbexportMatchesCbexportUnderGnuCobol() throws Exception {
        assertThat(goldenSet(CBEXPORT)).contains("g-harness OK: 6 datasets").doesNotContain("MISMATCH");
    }

    /**
     * CBIMPORT reads what CBEXPORT wrote: the reference EXPFILE of the CBEXPORT run (all five record types) plus one
     * record of an unknown type 'Z', which takes 2700-PROCESS-UNKNOWN-RECORD and writes ERROUT.
     */
    @Test
    void cbimportMatchesCbimportUnderGnuCobol() throws Exception {
        goldenSet(CBEXPORT);
        Path export = TARGET.resolve("CBEXPORT/reference/EXPFILE");
        byte[] records = Files.readAllBytes(export);
        assertThat(records.length % 500).isZero();
        byte[] unknown = java.util.Arrays.copyOfRange(records, records.length - 500, records.length);
        unknown[0] = 'Z';
        int sequence = records.length / 500 + 1;
        java.nio.ByteBuffer.wrap(unknown, 27, 4).putInt(sequence);
        Path input = Files.createDirectories(TARGET.resolve("CBIMPORT-input")).resolve("EXPFILE");
        Files.write(input, records);
        Files.write(input, unknown, java.nio.file.StandardOpenOption.APPEND);
        GoldenJob cbimport = new GoldenJob("CBIMPORT", "CBIMPORT",
                List.of(GnuCobol.REPO.resolve("app/cbl/CBIMPORT.cbl"), CEE3ABD),
                List.of(Ksds.input("EXPFILE", input, true, 500, 27, 4)),
                List.of("CUSTOUT", "ACCTOUT", "XREFOUT", "TRNXOUT", "CARDOUT", "ERROUT", SYSOUT), FROZEN_CLOCK,
                EMPTY_IMPORT_TABLES).withData(null, List.of("account", "card", "transaction"));

        assertThat(goldenSet(cbimport)).contains("g-harness OK: 12 datasets").doesNotContain("MISMATCH");
    }

    /**
     * COMBTRAN is JCL only (DFSORT, then IDCAMS REPRO into TRANSACT), so its reference is src/test/cobol/COMBTRAN.cbl.
     * The 300 DALYTRAN samples (the TRAN-RECORD layout) are dealt alternately into TRANSACT.BKUP and SYSTRAN; the
     * TRANSACT KSDS is compared as unloaded from PostgreSQL ({@code --unload-outputs}).
     */
    @Test
    void combtranMatchesItsSortAndReproReference() throws Exception {
        List<String> lines = Files.readAllLines(DATA.resolve("ASCII").resolve("dailytran.txt"),
                StandardCharsets.ISO_8859_1);
        java.io.ByteArrayOutputStream backup = new java.io.ByteArrayOutputStream();
        java.io.ByteArrayOutputStream systran = new java.io.ByteArrayOutputStream();
        for (int i = 0; i < lines.size(); i++) {
            byte[] record = (lines.get(i) + " ".repeat(350)).substring(0, 350).getBytes(StandardCharsets.ISO_8859_1);
            (i % 2 == 0 ? backup : systran).writeBytes(record);
        }
        Path dir = Files.createDirectories(TARGET.resolve("COMBTRAN-input"));
        Path sortin = Files.write(dir.resolve("SORTIN"), backup.toByteArray());
        Path sortin2 = Files.write(dir.resolve("SORTIN2"), systran.toByteArray());
        GoldenJob combtran = new GoldenJob("COMBTRAN", List.of(GnuCobol.SHIMS.resolve("COMBTRAN.cbl")),
                List.of(Ksds.input("SORTIN", sortin, true, 350, 0, 16), Ksds.input("SORTIN2", sortin2, true, 350, 0, 16),
                        new Ksds("TRANFILE", "TRANSACT", null, 350, 0, 16)),
                List.of("SORTOUT"), List.of("--dd=TRANSACT=" + TARGET.resolve("COMBTRAN").resolve("java").resolve("SORTOUT")))
                .withData(null, List.of("transaction"));

        assertThat(goldenSet(combtran)).contains("g-harness OK: 2 datasets").doesNotContain("MISMATCH");
    }

    @Test
    void tranreptMatchesCbtrn03cUnderGnuCobol() throws Exception {
        String report = goldenSet(TRANREPT);

        assertThat(report).contains("g-harness OK: 1 dataset").doesNotContain("MISMATCH");
    }

    @Test
    void tranreptStopsLikeCbtrn03cOnADateOutsideDateparm() throws Exception {
        String report = goldenSet(TRANREPT_DATEPARM);

        assertThat(report).contains("g-harness OK: 1 dataset").doesNotContain("MISMATCH");
    }

    @Test
    void creastmtMatchesCbstm03aUnderGnuCobol() throws Exception {
        String report = goldenSet(CREASTMT);

        assertThat(report).contains("g-harness OK: 2 datasets").doesNotContain("MISMATCH");
    }

    @Test
    void intcalcMatchesCbact04cAfterPosttran() throws Exception {
        String report = goldenSet(INTCALC);

        assertThat(report).contains("g-harness OK: 5 datasets").doesNotContain("MISMATCH");
        assertThat(TARGET.resolve("INTCALC/reference/TRANSACT")).as("POSTTRAN balances earn interest").isNotEmptyFile();
    }

    @Test
    void intcalcMatchesCbact04cWithOwnAndZeroRateGroups() throws Exception {
        String report = goldenSet(INTCALC_GROUPS);

        assertThat(report).contains("g-harness OK: 5 datasets").doesNotContain("MISMATCH");
    }

    @Test
    void intcalcMatchesCbact04cWithZeroBalances() throws Exception {
        String report = goldenSet(INTCALC_ZEROBAL);

        assertThat(report).contains("g-harness OK: 5 datasets").doesNotContain("MISMATCH");
    }

    @Test
    void prtcatblMatchesTheJclSortUnderGnuCobol() throws Exception {
        String report = goldenSet(PRTCATBL);

        assertThat(report).contains("g-harness OK: 1 dataset").doesNotContain("MISMATCH");
    }

    /** COBSWAIT's CALL 'MVSWAIT' runs through the C shim: SYSIN 00000020 waits 20 hundredths of a second. */
    @Test
    void cobswaitWaitsThroughTheMvswaitShim() throws Exception {
        Path work = Files.createDirectories(TARGET.resolve("WAITSTEP"));
        Path exe = GnuCobol.compile(work, "COBSWAIT", List.of(GnuCobol.REPO.resolve("app/cbl/COBSWAIT.cbl"),
                GnuCobol.SHIMS.resolve("MVSWAIT.c")));
        long start = System.nanoTime();
        GnuCobol.Run run = GnuCobol.run(exe, Map.of(), "00000020\n");

        assertThat(run.exitCode()).as(run.output()).isZero();
        assertThat((System.nanoTime() - start) / 1_000_000).isGreaterThanOrEqualTo(200);
    }

    /** Runs both sides and the comparison; returns the report and fails the test on any unexplained difference. */
    static String goldenSet(GoldenJob job) throws Exception {
        return goldenSet(job, false);
    }

    /**
     * {@code restart}: account-service is primed to refuse the first valid TRAN-ID (a conflicting posting row), so the
     * Java job abends after transaction-service posted it; the row is removed, the job restarted with the same
     * parameters, then a new instance is refused (no staged DALYTRAN is left that no instance completed). The services'
     * tables must still equal GnuCOBOL's single run, with one posting per TRAN-ID.
     */
    static String goldenSet(GoldenJob job, boolean restart) throws Exception {
        Path spec = GOLDEN.resolve(job.job() + ".tsv");
        List<String> specFiles = Files.readAllLines(spec).stream().filter(l -> !l.isBlank() && !l.startsWith("#"))
                .map(l -> l.split("\t")[1]).toList();
        // a KSDS the program only reads is proven unchanged below; one it writes or updates must be compared
        assertThat(specFiles).as("every output DD and KSDS of " + job.job() + " is compared").containsAll(job.outputs())
                .containsAll(job.indexedOutputs().stream().map(Ksds::dd).toList())
                .containsAll(job.stateKsds().stream()
                        .filter(k -> job.updated().isEmpty() || job.updated().contains(k.dd()))
                        .map(k -> "ASCII/" + asciiName(k)).toList());
        Path root = TARGET.resolve(job.name());
        deleteTree(root);
        Path data = job.edits().isEmpty() && job.prepare() == null ? DATA
                : editedData(root.resolve("app"), job.edits(), job.prepare());
        Path work = Files.createDirectories(root.resolve("work"));
        Path reference = Files.createDirectories(root.resolve("reference"));
        Path javaOut = Files.createDirectories(root.resolve("java"));

        // GnuCOBOL reference: KSDS loaded from app/data/ASCII, program run, KSDS state unloaded
        List<Path> sources = new ArrayList<>();
        for (Path source : patched(work, job)) {
            sources.add(GnuCobol.patched(work.resolve("shimmed"), source));
        }
        Path exe = GnuCobol.compile(work, job.job(), sources, job.extras().includes());
        Map<String, Path> dds = new LinkedHashMap<>();
        Map<String, Path> sequential = new LinkedHashMap<>();
        for (SeqInput in : job.inputs()) {
            sequential.put(in.dd(), fixedLength(data.resolve("ASCII").resolve(in.asciiFile()),
                    work.resolve(in.dd() + ".fb"), in.lrecl()));
        }
        dds.putAll(sequential);
        for (Ksds k : job.ksds()) {
            Path source = k.source() != null ? k.source() : k.asciiFile() == null
                    ? Files.createFile(work.resolve(k.name() + ".empty")) : data.resolve("ASCII").resolve(k.asciiFile());
            Path ksds = work.resolve(k.name() + ".ksds");
            GnuCobol.loadKsds(work, k.name(), source, ksds, k.lrecl(), k.keyOffset(), k.keyLength(), k.altOffset(),
                    k.altLength(), k.fixed());
            dds.put(k.dd(), ksds);
        }
        Path fixtures = Files.createDirectories(root.resolve("fixtures"));
        Map<String, Path> javaFixtures = new LinkedHashMap<>();
        for (Fixture f : job.extras().fixtures()) {
            Path file = Files.write(fixtures.resolve(f.dd() + (!f.reference() ? ".java" : f.java() ? ".both" : ".reference")),
                    f.content().build(data));
            if (f.java()) {
                javaFixtures.put(f.dd(), file);
            }
            if (f.reference() && f.keyLength() > 0) {
                Path ksds = work.resolve(f.dd() + ".fixture.ksds");
                GnuCobol.loadKsds(work, f.dd(), file, ksds, f.lrecl(), 0, f.keyLength());
                dds.put(f.dd(), ksds);
            } else if (f.reference()) {
                dds.put(f.dd(), file);
            }
        }
        job.outputs().stream().filter(dd -> !dd.equals(SYSOUT)).forEach(dd -> dds.put(dd, reference.resolve(dd)));
        job.indexedOutputs().forEach(k -> dds.put(k.dd(), work.resolve(k.dd() + ".out.ksds")));
        GnuCobol.Run cobol = GnuCobol.run(exe, dds, null);
        Files.writeString(root.resolve("reference.sysout"), cobol.output(), StandardCharsets.ISO_8859_1);
        assertThat(cobol.exitCode()).as("GnuCOBOL " + job.job() + " RC:\n" + tail(cobol.output()))
                .isEqualTo(job.returnCode());
        if (job.outputs().contains(SYSOUT)) {
            Files.writeString(reference.resolve(SYSOUT), cobol.output(), StandardCharsets.ISO_8859_1);
        }
        for (Ksds k : job.indexedOutputs()) {
            GnuCobol.unloadKsds(work, k.dd() + "O", dds.get(k.dd()), reference.resolve(k.dd()), k.lrecl(),
                    k.keyOffset(), k.keyLength(), true);
        }
        for (TableOutput t : TABLE_OUTPUTS.getOrDefault(job.job(), List.of())) {
            t.reference(reference.resolve(t.dd()), reference.resolve("ASCII").resolve(t.asciiFile()));
        }
        for (Ksds k : job.stateKsds()) {
            GnuCobol.unloadKsds(work, k.name(), dds.get(k.dd()), reference.resolve("ASCII").resolve(asciiName(k)),
                    k.lrecl(), k.keyOffset(), k.keyLength(), k.altOffset(), k.altLength());
            if (k.asciiFile() != null) {
                keepLineFraming(reference.resolve("ASCII").resolve(asciiName(k)),
                        data.resolve("ASCII").resolve(k.asciiFile()), k.lrecl());
            }
        }

        // Java: s3.3 load, s3.4 unload as the job's KSDS input, the job, s3.4 unload of the KSDS state
        // --replace also clears account.interest_cycles, so every run's INTCALC charges the same PARM month again
        dataLoader("--source=ASCII", "--replace", "--data-dir=" + data);
        Path input = root.resolve("java-input");
        // before the job the unload must round-trip the samples exactly (reviewed masks only), or the inputs differ
        dataLoader("--source=ASCII", "--data-dir=" + data, "--unload=" + input);
        List<String> batch = new ArrayList<>(List.of(JAVA, "-jar", jar("batch-service").toString(),
                "--job=" + job.job(), "--param=GOLDEN=" + job.name(), "--param=RUN=" + java.util.UUID.randomUUID()));
        // a KSDS the program writes or updates is bound as a copy of its unload; the job's file is its state after
        Path updated = Files.createDirectories(root.resolve("java-ksds"));
        Path direct = Files.createDirectories(root.resolve("java-input-dd"));
        boolean services = job.staged();
        for (Ksds k : services ? List.<Ksds>of() : job.ksds()) {
            if (k.source() != null) {
                Path copy = Files.copy(k.source(), direct.resolve(k.dd()));
                batch.add("--dd=" + k.dd() + "=" + copy);
            } else if (job.updated().contains(k.dd())) {
                Path file = updated.resolve(asciiName(k));
                if (k.asciiFile() != null) {
                    Files.copy(input.resolve("ASCII").resolve(k.asciiFile()), file);
                }
                batch.add("--dd=" + k.dd() + "=" + file);
            } else if (k.asciiFile() != null) {
                batch.add("--dd=" + k.dd() + "=" + input.resolve("ASCII").resolve(k.asciiFile()));
            }
        }
        if (!services) {
            sequential.forEach((dd, file) -> batch.add("--dd=" + dd + "=" + file));
        }
        // input DDs are opened INPUT by the COBOL program: the Java job must leave them unchanged
        Map<Path, byte[]> inputs = new java.util.LinkedHashMap<>();
        for (Path file : sequential.values()) {
            inputs.put(file, Files.readAllBytes(file));
        }
        for (Ksds k : services ? List.<Ksds>of() : job.ksds()) {
            if ((k.source() != null || k.asciiFile() != null) && !job.updated().contains(k.dd())) {
                Path file = k.source() != null ? direct.resolve(k.dd()) : input.resolve("ASCII").resolve(k.asciiFile());
                inputs.put(file, Files.readAllBytes(file));
            }
        }
        for (Map.Entry<String, Path> f : javaFixtures.entrySet()) {
            batch.add("--dd=" + f.getKey() + "=" + f.getValue());
            inputs.put(f.getValue(), Files.readAllBytes(f.getValue()));
        }
        job.outputs().forEach(dd -> batch.add("--dd=" + dd + "=" + javaOut.resolve(dd)));
        job.indexedOutputs().forEach(k -> batch.add("--dd=" + k.dd() + "=" + javaOut.resolve(k.dd())));
        batch.addAll(job.javaArgs());
        Map<String, String> batchEnv = batchEnv(work);
        List<Process> started = new ArrayList<>();
        GnuCobol.Run javaRun;
        try {
            startServices(job.services(), root, started, batchEnv);
            if (restart) {
                String first = firstPosted(sequential.get("DALYTRAN"), reference.resolve("DALYREJS"));
                execute("account", "INSERT INTO account.account_postings (tran_id, acct_id, amt, curr_bal_before,"
                        + " curr_bal_after, curr_cyc_credit_after, curr_cyc_debit_after) VALUES ('" + first
                        + "', 0, 0.01, 0, 0, 0, 0)");
                GnuCobol.Run failed = GnuCobol.exec(batch, batchEnv, null, work);
                Files.writeString(root.resolve("java-abend.log"), failed.output(), StandardCharsets.UTF_8);
                assertThat(failed.exitCode()).as("Java " + job.job() + " with account posting " + first
                        + " refused:\n" + tail(failed.output())).isNotIn(0, job.returnCode());
                assertThat(count("transaction", "select count(*) from transaction.posting_outbox where tran_id = '"
                        + first + "'")).as("transaction-service posted " + first + " before the abend").isOne();
                execute("account", "DELETE FROM account.account_postings WHERE tran_id = '" + first + "'");
            }
            javaRun = GnuCobol.exec(batch, batchEnv, null, work);
            if (restart) {
                Files.writeString(root.resolve("java-restart.log"), javaRun.output(), StandardCharsets.UTF_8);
                assertThat(javaRun.exitCode()).as("Java " + job.job() + " restart RC:\n" + tail(javaRun.output()))
                        .isEqualTo(job.returnCode());
                List<String> replay = new ArrayList<>(batch);
                replay.replaceAll(a -> a.equals("--param=GOLDEN=" + job.name())
                        ? "--param=GOLDEN=" + job.name() + "-REPLAY" : a);
                byte[] restarted = Files.readAllBytes(javaOut.resolve("DALYREJS"));
                GnuCobol.Run again = GnuCobol.exec(replay, batchEnv, null, work);
                Files.writeString(root.resolve("java-replay.log"), again.output(), StandardCharsets.UTF_8);
                assertThat(again.exitCode()).as("a new instance finds no staged DALYTRAN left to post:\n"
                        + tail(again.output())).isNotIn(0, job.returnCode());
                assertThat(javaOut.resolve("DALYREJS")).as("the refused replay leaves the restart's DALYREJS")
                        .hasBinaryContent(restarted);
            }
        } finally {
            stopAll(started);
        }
        Files.writeString(root.resolve("java.log"), javaRun.output(), StandardCharsets.UTF_8);
        assertThat(javaRun.exitCode()).as("Java " + job.job() + " RC:\n" + tail(javaRun.output()))
                .isEqualTo(job.returnCode());
        for (Map.Entry<Path, byte[]> in : inputs.entrySet()) {
            assertThat(in.getKey()).as("Java " + job.job() + " changed its input " + in.getKey().getFileName())
                    .isRegularFile().hasBinaryContent(in.getValue());
        }
        dataLoader(8, "--source=ASCII", "--data-dir=" + data, "--unload=" + javaOut);
        // TCATBALF is always canonical (its reviewed FILLER row expects spaces); ACCTDATA only when the posting services
        // rewrite it, so other jobs (CBIMPORT) keep its source forms
        Path canonical = root.resolve("java-outputs");
        dataLoader("--source=ASCII", "--data-dir=" + data, "--unload=" + canonical, "--unload-outputs");
        try (java.util.stream.Stream<Path> files = Files.walk(canonical)) {
            for (Path file : files.filter(Files::isRegularFile).toList()) {
                String name = file.getFileName().toString();
                if (services || !name.equals("acctdata.txt")) {
                    Path target = javaOut.resolve(canonical.relativize(file));
                    Files.createDirectories(target.getParent());
                    Files.copy(file, target, java.nio.file.StandardCopyOption.REPLACE_EXISTING);
                }
            }
        }
        if (services) {
            long posted = count("transaction", "select count(*) from transaction.posting_outbox");
            assertThat(count("transaction", "select count(*) from transaction.transactions")).as("one TRANSACT per post")
                    .isEqualTo(posted);
            assertThat(count("account", "select count(*) from account.account_postings"))
                    .as("one account delta per TRAN-ID").isEqualTo(posted);
        }
        for (Ksds k : services ? List.<Ksds>of() : job.ksds()) {
            if (job.updated().contains(k.dd())) {
                Files.copy(updated.resolve(asciiName(k)), javaOut.resolve("ASCII").resolve(asciiName(k)),
                        StandardCopyOption.REPLACE_EXISTING);
            }
        }

        GnuCobol.Run check = GnuCobol.exec(List.of(JAVA, "-jar", jar("data-loader").toString(),
                "--golden=" + spec, "--reference=" + reference, "--actual=" + javaOut),
                Map.of(), null, work);
        String report = check.output().lines().filter(l -> !l.startsWith("NOTE: Picked up JDK_JAVA_OPTIONS"))
                .collect(Collectors.joining("\n", "", "\n"));
        Files.writeString(TARGET.resolve(job.name() + ".txt"), report, StandardCharsets.UTF_8);
        System.out.println("golden set " + job.name() + ":\n" + report);
        assertThat(check.exitCode()).as("g-harness " + job.name() + ":\n" + report).isZero();
        return report;
    }

    /** The job's sources, each {@link SourcePatch}ed source replaced by a checked, patched copy in {@code work}. */
    private static List<Path> patched(Path work, GoldenJob job) throws IOException {
        List<Path> sources = new ArrayList<>();
        for (Path source : job.sources()) {
            List<SourcePatch> patches = job.extras().patches().stream()
                    .filter(p -> source.endsWith(p.source())).toList();
            if (patches.isEmpty()) {
                sources.add(source);
                continue;
            }
            List<String> lines = new ArrayList<>(Files.readAllLines(source, StandardCharsets.ISO_8859_1));
            for (SourcePatch p : patches) {
                assertThat(lines.get(p.first() - 1).trim()).as("patch " + p.reason() + " at " + source + ":" + p.first())
                        .startsWith(p.firstText());
                assertThat(lines.get(p.last() - 1).trim()).as("patch " + p.reason() + " at " + source + ":" + p.last())
                        .startsWith(p.lastText());
                for (int i = p.first() - 1; i < p.last(); i++) {
                    String line = lines.get(i);
                    lines.set(i, line.length() < 7 ? line : line.substring(0, 6) + "*" + line.substring(7));
                }
            }
            Path copy = Files.createDirectories(work.resolve("patched")).resolve(source.getFileName());
            Files.write(copy, lines, StandardCharsets.ISO_8859_1);
            sources.add(copy);
        }
        return sources;
    }

    /**
     * A copy of app/data built by {@code prepare} (if any), then with edited files; the rest of app/ (cpy, ...) is
     * linked, as the loader reads data/../cpy.
     */
    private static Path editedData(Path app, Map<String, UnaryOperator<String>> edits, DataStep prepare)
            throws Exception {
        Path data = app.resolve(DATA.getFileName());
        Path ascii = Files.createDirectories(data.resolve("ASCII"));
        try (var siblings = Files.list(DATA.getParent())) {
            for (Path sibling : siblings.filter(p -> !p.getFileName().equals(DATA.getFileName())).toList()) {
                Files.createSymbolicLink(app.resolve(sibling.getFileName()), sibling);
            }
        }
        try (var files = Files.list(DATA.resolve("ASCII"))) {
            for (Path file : files.filter(Files::isRegularFile).toList()) {
                Files.copy(file, ascii.resolve(file.getFileName()));
            }
        }
        if (prepare != null) {
            prepare.prepare(ascii, Files.createDirectories(app.resolveSibling("prepare")));
        }
        for (Map.Entry<String, UnaryOperator<String>> edit : edits.entrySet()) {
            Path file = ascii.resolve(edit.getKey());
            List<String> lines = Files.readAllLines(file, StandardCharsets.ISO_8859_1).stream().map(edit.getValue())
                    .filter(java.util.Objects::nonNull).toList();
            Files.write(file, lines, StandardCharsets.ISO_8859_1);
        }
        return data;
    }

    /** A line-sequential file as RECFM=F: each line (terminator dropped) padded with spaces to LRECL. */
    static Path fixedLength(Path lineSequential, Path target, int lrecl) throws IOException {
        StringBuilder records = new StringBuilder();
        for (String line : Files.readAllLines(lineSequential, StandardCharsets.ISO_8859_1)) {
            String record = line.endsWith("\r") ? line.substring(0, line.length() - 1) : line;
            assertThat(record.length()).as(lineSequential + " line longer than LRECL " + lrecl)
                    .isLessThanOrEqualTo(lrecl);
            records.append(record).append(" ".repeat(lrecl - record.length()));
        }
        Files.writeString(target, records, StandardCharsets.ISO_8859_1);
        return target;
    }

    /** Edits the records whose key (at {@code offset}, {@code length}) is listed. */
    private static UnaryOperator<String> byKey(int offset, int length, Map<String, UnaryOperator<String>> edits) {
        return record -> record.length() < offset + length ? record
                : edits.getOrDefault(record.substring(offset, offset + length), UnaryOperator.identity()).apply(record);
    }

    /** {@code record} with {@code value} at {@code offset}, padded with spaces to reach it. */
    private static String splice(String record, int offset, String value) {
        String padded = record.length() < offset + value.length()
                ? record + " ".repeat(offset + value.length() - record.length()) : record;
        return padded.substring(0, offset) + value + padded.substring(offset + value.length());
    }

    private static void execute(String service, String sql) throws Exception {
        try (Connection c = DriverManager.getConnection(ENV.get("CARDDEMO_DB_URL"), CarddemoPostgres.username(service),
                CarddemoPostgres.password(service)); Statement st = c.createStatement()) {
            st.execute(sql);
        }
    }

    private static long count(String service, String sql) throws Exception {
        try (Connection c = DriverManager.getConnection(ENV.get("CARDDEMO_DB_URL"), CarddemoPostgres.username(service),
                CarddemoPostgres.password(service)); Statement st = c.createStatement();
             ResultSet rs = st.executeQuery(sql)) {
            rs.next();
            return rs.getLong(1);
        }
    }

    private static Map<String, String> batchEnv(Path work) {
        return new HashMap<>(Map.of(
                "SPRING_DATASOURCE_URL", ENV.get("CARDDEMO_DB_URL"),
                "SPRING_DATASOURCE_USERNAME", CarddemoPostgres.username("batch"),
                "SPRING_DATASOURCE_PASSWORD", CarddemoPostgres.password("batch"),
                "CARDDEMO_BATCH_DATASETS_ROOT", work.resolve("datasets").toString()));
    }

    /** Starts auth-service (when any service is needed), then each service; their URLs go into {@code batchEnv}. */
    private static void startServices(List<String> services, Path root, List<Process> started,
                                      Map<String, String> batchEnv) throws Exception {
        Map<String, String> serviceEnv = new HashMap<>();
        if (!services.isEmpty()) {
            // /internal/v1 needs a service JWT (ADR-0008 / architecture §10): auth-service with a generated key and
            // batch-service client secret, both passed through env as Compose and CI do.
            String batchSecret = ServiceTokenFixture.clientSecret();
            String auth = startService("auth", root.resolve("auth-service.log"), started, Map.of(
                    "CARDDEMO_AUTH_SIGNINGKEY", ServiceTokenFixture.signingKeyPem(),
                    "CARDDEMO_AUTH_CLIENTS_BATCH_SECRET", batchSecret));
            serviceEnv.put("CARDDEMO_INTERNALAUTH_JWKSURI", auth + "/.well-known/jwks.json");
            batchEnv.put("CARDDEMO_INTERNALAUTH_TOKENURI", auth + "/oauth2/token");
            batchEnv.put("CARDDEMO_INTERNALAUTH_CLIENTSECRET", batchSecret);
        }
        for (String service : services) {
            String url = startService(service, root.resolve(service + "-service.log"), started, serviceEnv);
            batchEnv.put("CARDDEMO_BATCH_" + service.toUpperCase(Locale.ROOT) + "_SERVICE_URL", url);
        }
    }

    private static void stopAll(List<Process> started) throws InterruptedException {
        for (Process p : started) {
            p.destroy();
            if (!p.waitFor(30, java.util.concurrent.TimeUnit.SECONDS)) {
                p.destroyForcibly();
            }
        }
    }

    private static List<List<String>> rows(String service, String sql) throws Exception {
        List<List<String>> rows = new ArrayList<>();
        try (Connection c = DriverManager.getConnection(ENV.get("CARDDEMO_DB_URL"), CarddemoPostgres.username(service),
                CarddemoPostgres.password(service)); Statement st = c.createStatement();
             ResultSet rs = st.executeQuery(sql)) {
            while (rs.next()) {
                List<String> row = new ArrayList<>();
                for (int i = 1; i <= rs.getMetaData().getColumnCount(); i++) {
                    row.add(rs.getString(i));
                }
                rows.add(row);
            }
        }
        return rows;
    }

    private static String scalar(String service, String sql) throws Exception {
        try (Connection c = DriverManager.getConnection(ENV.get("CARDDEMO_DB_URL"), CarddemoPostgres.username(service),
                CarddemoPostgres.password(service)); Statement st = c.createStatement();
             ResultSet rs = st.executeQuery(sql)) {
            rs.next();
            return rs.getString(1);
        }
    }

    /** TRAN-ID of the first DALYTRAN record GnuCOBOL did not write to DALYREJS (CBTRN02C posted it). */
    private static String firstPosted(Path dalytran, Path dalyrejs) throws IOException {
        byte[] in = Files.readAllBytes(dalytran);
        byte[] rejs = Files.readAllBytes(dalyrejs);
        Set<String> rejected = new java.util.HashSet<>();
        for (int i = 0; i + 430 <= rejs.length; i += 430) {
            rejected.add(new String(rejs, i, 16, StandardCharsets.ISO_8859_1));
        }
        for (int i = 0; i + 350 <= in.length; i += 350) {
            String id = new String(in, i, 16, StandardCharsets.ISO_8859_1);
            if (!rejected.contains(id)) {
                assertThat(id).matches("[0-9A-Za-z]{16}");
                return id;
            }
        }
        throw new AssertionError("every DALYTRAN record was rejected");
    }

    private static int freePort() throws IOException {
        try (ServerSocket socket = new ServerSocket(0)) {
            return socket.getLocalPort();
        }
    }

    /**
     * POSTTRAN (CBTRN02C) under GnuCOBOL on the sample DALYTRAN (RECFM=F, 350): its ACCTDATA and TCATBALF replace the
     * copies in {@code ascii}. CBTRN02C ends RC 4 when it rejected transactions, as the samples make it do.
     */
    static void postTran(Path ascii, Path work) throws Exception {
        Path exe = GnuCobol.compile(work, "POSTTRAN", List.of(GnuCobol.REPO.resolve("app/cbl/CBTRN02C.cbl"),
                GnuCobol.SHIMS.resolve("CEE3ABD.c")));
        StringBuilder dalytran = new StringBuilder();
        for (String line : Files.readAllLines(ascii.resolve("dailytran.txt"), StandardCharsets.ISO_8859_1)) {
            String record = line.endsWith("\r") ? line.substring(0, line.length() - 1) : line;
            dalytran.append(String.format("%-350.350s", record));
        }
        Path dalytranFile = Files.writeString(work.resolve("DALYTRAN"), dalytran, StandardCharsets.ISO_8859_1);
        Path empty = Files.createFile(work.resolve("TRANSACT.empty"));
        Map<String, Path> dds = new LinkedHashMap<>();
        dds.put("DALYTRAN", dalytranFile);
        dds.put("DALYREJS", work.resolve("DALYREJS"));
        record File(String dd, String name, Path source, int lrecl, int keyLength) {
        }
        List<File> ksds = List.of(new File("TRANFILE", "TRANSACT", empty, 350, 16),
                new File("XREFFILE", "CARDXREF", ascii.resolve("cardxref.txt"), 50, 16),
                new File("ACCTFILE", "ACCTDATA", ascii.resolve("acctdata.txt"), 300, 11),
                new File("TCATBALF", "TCATBALF", ascii.resolve("tcatbal.txt"), 50, 17));
        for (File f : ksds) {
            Path file = work.resolve(f.name() + ".ksds");
            GnuCobol.loadKsds(work, f.name(), f.source(), file, f.lrecl(), 0, f.keyLength());
            dds.put(f.dd(), file);
        }
        GnuCobol.Run run = GnuCobol.run(exe, dds, null);
        Files.writeString(work.resolve("POSTTRAN.sysout"), run.output(), StandardCharsets.ISO_8859_1);
        assertThat(run.exitCode()).as("GnuCOBOL POSTTRAN RC:\n" + tail(run.output())).isIn(0, 4);
        for (File f : ksds.subList(2, 4)) {
            GnuCobol.unloadKsds(work, f.name(), dds.get(f.dd()), f.source(), f.lrecl(), 0, f.keyLength());
        }
    }

    /**
     * REPRO under COB_LS_FIXED pads every unloaded line to LRECL; a record the job left as it was keeps the sample's own
     * line (cardxref.txt drops CARD-XREF-RECORD's trailing FILLER), as the s3.4 unload does from its source forms.
     * Only trailing-space framing is restored: any byte the job changed still differs.
     */
    static void keepLineFraming(Path unloaded, Path source, int lrecl) throws IOException {
        Map<String, String> framed = new HashMap<>();
        for (String line : Files.readAllLines(source, StandardCharsets.ISO_8859_1)) {
            if (line.length() < lrecl) {
                framed.putIfAbsent(String.format("%-" + lrecl + "s", line), line);
            }
        }
        if (!framed.isEmpty()) {
            List<String> lines = Files.readAllLines(unloaded, StandardCharsets.ISO_8859_1).stream()
                    .map(line -> framed.getOrDefault(line, line)).toList();
            Files.write(unloaded, lines, StandardCharsets.ISO_8859_1);
        }
    }

    /** Starts {@code <service>-service.jar} on a free port with its own DB role; returns its base URL once healthy. */
    private static String startService(String service, Path log, List<Process> started, Map<String, String> env)
            throws Exception {
        int port;
        try (ServerSocket socket = new ServerSocket(0)) {
            port = socket.getLocalPort();
        }
        ProcessBuilder builder = new ProcessBuilder(JAVA, "-jar", jar(service + "-service").toString(),
                "--server.port=" + port);
        builder.environment().put("SPRING_DATASOURCE_URL", ENV.get("CARDDEMO_DB_URL"));
        builder.environment().put("SPRING_DATASOURCE_USERNAME", CarddemoPostgres.username(service));
        builder.environment().put("SPRING_DATASOURCE_PASSWORD", CarddemoPostgres.password(service));
        builder.environment().put("CARDDEMO_COPYBOOK_DIR", GnuCobol.REPO.resolve("app/cpy").toString());
        builder.environment().putAll(env);
        builder.redirectErrorStream(true).redirectOutput(log.toFile());
        Process process = builder.start();
        started.add(process);
        String url = "http://localhost:" + port;
        HttpClient http = HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(2)).build();
        long deadline = System.nanoTime() + Duration.ofSeconds(120).toNanos();
        while (System.nanoTime() < deadline) {
            assertThat(process.isAlive()).as(service + "-service exited:\n" + tail(Files.readString(log))).isTrue();
            try {
                HttpResponse<String> health = http.send(HttpRequest.newBuilder(URI.create(url + "/actuator/health"))
                        .timeout(Duration.ofSeconds(2)).build(), HttpResponse.BodyHandlers.ofString());
                if (health.statusCode() == 200) {
                    return url;
                }
            } catch (IOException e) {
                // not listening yet
            }
            Thread.sleep(500);
        }
        throw new AssertionError(service + "-service not healthy after 120 s:\n" + tail(Files.readString(log)));
    }

    private static String asciiName(Ksds k) {
        return k.asciiFile() != null ? k.asciiFile() : k.name().toLowerCase(Locale.ROOT) + ".txt";
    }

    private static void dataLoader(String... args) throws IOException, InterruptedException {
        dataLoader(0, args);
    }

    /**
     * Runs {@code java -jar data-loader.jar}; {@code allowed} is a second accepted exit code: an unload after a batch
     * job differs from the sample files it is compared with (g-roundtrip, exit 8) wherever the job updated a row.
     */
    private static void dataLoader(int allowed, String... args) throws IOException, InterruptedException {
        List<String> command = new ArrayList<>(List.of(JAVA, "-jar", jar("data-loader").toString()));
        command.addAll(List.of(args));
        GnuCobol.Run run = GnuCobol.exec(command, ENV, null, TARGET);
        assertThat(run.exitCode()).as(String.join(" ", args) + ":\n" + tail(run.output())).isIn(0, allowed);
    }

    private static Path jar(String module) {
        Path jar = CarddemoPaths.find("modernization/" + module).resolve("target/" + module + ".jar");
        assertThat(jar).as("package " + module + " first (mvn -pl verification -am verify)").isRegularFile();
        return jar;
    }

    private static String tail(String text) {
        return text.length() <= 4000 ? text : "..." + text.substring(text.length() - 4000);
    }

    private static void deleteTree(Path root) throws IOException {
        if (Files.exists(root)) {
            try (var paths = Files.walk(root)) {
                for (Path p : paths.sorted(Comparator.reverseOrder()).toList()) {
                    Files.delete(p);
                }
            }
        }
    }
}
