package com.carddemo.batch.cbexport;

import com.carddemo.batch.framework.BatchAbendException;
import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.batch.framework.DatasetResolver;
import com.carddemo.batch.framework.GdgCatalog;
import com.carddemo.batch.framework.Idcams;
import com.carddemo.batch.framework.JclJobs;
import com.carddemo.batch.framework.JdbcWorkDataset;
import com.carddemo.batch.framework.RecordFormat;
import com.carddemo.batch.utility.CobolClock;
import com.carddemo.batch.utility.JobFiles;
import com.carddemo.batch.utility.KsdsImage;
import com.carddemo.batch.utility.Sysout;
import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.traceability.CobolSource;
import java.io.ByteArrayOutputStream;
import java.nio.file.Path;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import org.springframework.batch.core.job.Job;
import org.springframework.batch.core.job.parameters.InvalidJobParametersException;
import org.springframework.batch.core.scope.context.ChunkContext;
import org.springframework.batch.core.step.StepContribution;
import org.springframework.batch.core.step.StepExecution;
import org.springframework.batch.infrastructure.repeat.RepeatStatus;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.jdbc.core.JdbcTemplate;

/**
 * Job {@code CBEXPORT} (app/jcl/CBEXPORT.jcl), the branch-migration export. STEP01 (IDCAMS DELETE/DEFINE of the
 * EXPORT.DATA KSDS) empties the batch work dataset {@code EXPORT.DATA}. STEP02 runs CBEXPORT: customers, accounts,
 * cross-references, transactions and cards, each KSDS read in key order, become CVEXPORT records numbered 1, 2, ...
 * (the EXPFILE key), written in key order as RECFM=F, LRECL 500 (the KSDS unloaded). The KSDS DDs are their unloads
 * (line sequential); they are opened INPUT and left unchanged. {@code --param=CODEPAGE=EBCDIC} writes EXPFILE in cp037,
 * as z/OS does (DISPLAY bytes translated, COMP/COMP-3 unchanged); ASCII is the default.
 */
@Configuration(proxyBeanMethods = false)
@CobolSource(program = "CBEXPORT")
public class CbExportJobConfiguration {

    public static final String JOB = "CBEXPORT";
    public static final String OUTPUT = "EXPFILE";
    public static final String CLUSTER = "EXPORT.DATA";

    /** The input KSDS DDs in the order 0000-MAIN-PROCESSING exports them. */
    @CobolSource(program = "CBEXPORT", paragraph = "1100-OPEN-FILES")
    enum Input {
        CUSTFILE(500, 9, "customer", "Customers"),
        ACCTFILE(300, 11, "account", "Accounts"),
        XREFFILE(50, 16, "cross-reference", "Cross-references"),
        TRANSACT(350, 16, "transaction", "Transactions"),
        CARDFILE(150, 16, "card", "Cards");

        final int lrecl;
        final int keyLength;
        final String noun;
        final String plural;

        Input(int lrecl, int keyLength, String noun, String plural) {
            this.lrecl = lrecl;
            this.keyLength = keyLength;
            this.noun = noun;
            this.plural = plural;
        }
    }

    @Bean
    Job cbExportJob(JclJobs jcl, Idcams idcams, DatasetResolver resolver, JdbcTemplate jdbc) {
        JdbcWorkDataset cluster = new JdbcWorkDataset(jdbc, CLUSTER);
        String[] inputs = java.util.Arrays.stream(Input.values()).map(Enum::name).toArray(String[]::new);
        return jcl.job(JOB)
                .validator(parameters -> {
                    jcl.requiredDds(inputs).validate(parameters);
                    String reference = parameters.getString(BatchCommandLine.DD_PREFIX + OUTPUT);
                    if (reference == null || GdgCatalog.isRelativeReference(reference)) {
                        throw new InvalidJobParametersException("output DD " + OUTPUT + " must name a file");
                    }
                    ExportRecords.codePage(parameters);
                })
                .start(idcams.deleteDefine("STEP01", cluster))
                .next(jcl.tasklet("STEP02", new Step02(resolver, cluster)::execute).build())
                .build();
    }

    /** STEP02 EXEC PGM=CBEXPORT. */
    @CobolSource(program = "CBEXPORT")
    static final class Step02 {
        private final DatasetResolver resolver;
        private final JdbcWorkDataset cluster;

        Step02(DatasetResolver resolver, JdbcWorkDataset cluster) {
            this.resolver = resolver;
            this.cluster = cluster;
        }

        @CobolSource(program = "CBEXPORT", paragraph = "0000-MAIN-PROCESSING")
        RepeatStatus execute(StepContribution contribution, ChunkContext context)
                throws InvalidJobParametersException {
            StepExecution step = contribution.getStepExecution();
            Sysout sysout = new Sysout("CBEXPORT");
            try {
                Export export = new Export(sysout, ExportRecords.timestamp(CobolClock.now(step)));
                Map<String, Path> paths = new LinkedHashMap<>();
                for (Input input : Input.values()) {
                    paths.put(input.name(), resolver.resolve(step, input.name(), null));
                }
                Path expfile = resolver.resolve(step, OUTPUT, null);
                JobFiles.checkDistinct(paths, Map.of(OUTPUT, expfile));
                Map<Input, List<byte[]>> records = export.initialize(paths);
                byte[] data = export.run(records);
                CodePage codePage = ExportRecords.codePage(step.getJobParameters());
                abendOnFailure(sysout, "6000-FINALIZE", () -> {
                    cluster.truncate();
                    cluster.load(RecordFormat.FB.read(data, ExportRecords.LENGTH));
                    JobFiles.write(expfile, recode(data, codePage));
                    return null;
                });
                export.finish();
                contribution.incrementWriteCount(export.total);
                return RepeatStatus.FINISHED;
            } finally {
                sysout.close(step);
            }
        }
    }

    /** CBEXPORT's working storage: the timestamp, sequence counter and statistics. */
    @CobolSource(program = "CBEXPORT")
    static final class Export {
        private final Sysout sysout;
        private final String timestamp;
        private final Map<Input, Long> exported = new LinkedHashMap<>();
        private long total;

        Export(Sysout sysout, String timestamp) {
            this.sysout = sysout;
            this.timestamp = timestamp;
        }

        /** 1000-INITIALIZE: start message, 1050-GENERATE-TIMESTAMP, 1100-OPEN-FILES, export date and time. */
        @CobolSource(program = "CBEXPORT", paragraph = "1000-INITIALIZE")
        Map<Input, List<byte[]>> initialize(Map<String, Path> paths) {
            sysout.display("CBEXPORT: Starting Customer Data Export");
            Map<Input, byte[]> opened = new LinkedHashMap<>();
            for (Input input : Input.values()) {
                opened.put(input, abendOnFailure(sysout, "1100-OPEN-FILES",
                        () -> JobFiles.read(input.name(), paths.get(input.name()))));
            }
            sysout.display("CBEXPORT: Export Date: " + timestamp.substring(0, 10));
            sysout.display("CBEXPORT: Export Time: " + timestamp.substring(11, 19));
            Map<Input, List<byte[]>> records = new LinkedHashMap<>();
            opened.forEach((input, bytes) -> records.put(input, abendOnFailure(sysout, readParagraph(input),
                    () -> KsdsImage.read(bytes, input.lrecl, input.keyLength))));
            return records;
        }

        /** 2000/3000/4000/5000/5500: each file in turn, one export record per input record. */
        @CobolSource(program = "CBEXPORT", paragraph = "2000-EXPORT-CUSTOMERS")
        @CobolSource(program = "CBEXPORT", paragraph = "3000-EXPORT-ACCOUNTS")
        @CobolSource(program = "CBEXPORT", paragraph = "4000-EXPORT-XREFS")
        @CobolSource(program = "CBEXPORT", paragraph = "5000-EXPORT-TRANSACTIONS")
        @CobolSource(program = "CBEXPORT", paragraph = "5500-EXPORT-CARDS")
        byte[] run(Map<Input, List<byte[]>> records) {
            ByteArrayOutputStream out = new ByteArrayOutputStream();
            for (Input input : Input.values()) {
                sysout.display("CBEXPORT: Processing " + input.noun + " records");
                long count = 0;
                for (byte[] record : records.get(input)) {
                    long sequence = total + 1;
                    out.writeBytes(abendOnFailure(sysout, createParagraph(input),
                            () -> create(input, record, sequence)));
                    total = sequence;
                    count++;
                }
                exported.put(input, count);
                sysout.display("CBEXPORT: " + input.plural + " exported: " + nine(count));
            }
            return out.toByteArray();
        }

        private byte[] create(Input input, byte[] record, long sequence) {
            return switch (input) {
                case CUSTFILE -> ExportRecords.customer(record, timestamp, sequence);
                case ACCTFILE -> ExportRecords.account(record, timestamp, sequence);
                case XREFFILE -> ExportRecords.xref(record, timestamp, sequence);
                case TRANSACT -> ExportRecords.transaction(record, timestamp, sequence);
                case CARDFILE -> ExportRecords.card(record, timestamp, sequence);
            };
        }

        /** 6000-FINALIZE: close the files and DISPLAY the statistics. */
        @CobolSource(program = "CBEXPORT", paragraph = "6000-FINALIZE")
        void finish() {
            sysout.display("CBEXPORT: Export completed");
            sysout.display("CBEXPORT: Customers Exported: " + nine(exported.get(Input.CUSTFILE)));
            sysout.display("CBEXPORT: Accounts Exported: " + nine(exported.get(Input.ACCTFILE)));
            sysout.display("CBEXPORT: XRefs Exported: " + nine(exported.get(Input.XREFFILE)));
            sysout.display("CBEXPORT: Transactions Exported: " + nine(exported.get(Input.TRANSACT)));
            sysout.display("CBEXPORT: Cards Exported: " + nine(exported.get(Input.CARDFILE)));
            sysout.display("CBEXPORT: Total Records Exported: " + nine(total));
        }

        private static String readParagraph(Input input) {
            return switch (input) {
                case CUSTFILE -> "2100-READ-CUSTOMER-RECORD";
                case ACCTFILE -> "3100-READ-ACCOUNT-RECORD";
                case XREFFILE -> "4100-READ-XREF-RECORD";
                case TRANSACT -> "5100-READ-TRANSACTION-RECORD";
                case CARDFILE -> "5600-READ-CARD-RECORD";
            };
        }

        private static String createParagraph(Input input) {
            return switch (input) {
                case CUSTFILE -> "2200-CREATE-CUSTOMER-EXP-REC";
                case ACCTFILE -> "3200-CREATE-ACCOUNT-EXP-REC";
                case XREFFILE -> "4200-CREATE-XREF-EXPORT-RECORD";
                case TRANSACT -> "5200-CREATE-TRAN-EXP-REC";
                case CARDFILE -> "5700-CREATE-CARD-EXPORT-RECORD";
            };
        }
    }

    /** EXPFILE in {@code CODEPAGE}; {@code EXPORT.DATA} keeps the ASCII form the other batch work datasets hold. */
    static byte[] recode(byte[] data, CodePage codePage) {
        ByteArrayOutputStream out = new ByteArrayOutputStream(data.length);
        for (byte[] record : RecordFormat.FB.read(data, ExportRecords.LENGTH)) {
            out.writeBytes(ExportRecords.recode(record, CodePage.ASCII, codePage));
        }
        return out.toByteArray();
    }

    /** {@code PIC 9(09)} as DISPLAYed. */
    static String nine(long value) {
        return String.format("%09d", value % 1_000_000_000L);
    }

    /** 9999-ABEND-PROGRAM: DISPLAY 'CBEXPORT: ABENDING PROGRAM', CALL 'CEE3ABD' (no ABCODE: U4038 in Java). */
    @CobolSource(program = "CBEXPORT", paragraph = "9999-ABEND-PROGRAM")
    static <T> T abendOnFailure(Sysout sysout, String paragraph, java.util.function.Supplier<T> operation) {
        try {
            return operation.get();
        } catch (BatchAbendException e) {
            throw e;
        } catch (RuntimeException e) {
            sysout.display("ERROR: " + paragraph + ": " + e.getMessage());
            sysout.display("CBEXPORT: ABENDING PROGRAM");
            throw new BatchAbendException(BatchAbendException.UNHANDLED_CONDITION, "CBEXPORT", paragraph,
                    e.getMessage(), e);
        }
    }
}
