package com.carddemo.batch.cbimport;

import com.carddemo.batch.cbexport.ExportRecords;
import com.carddemo.batch.framework.BatchAbendException;
import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.batch.framework.DatasetResolver;
import com.carddemo.batch.framework.GdgCatalog;
import com.carddemo.batch.framework.JclJobs;
import com.carddemo.batch.framework.RecordFormat;
import com.carddemo.batch.framework.ReturnCode;
import com.carddemo.batch.utility.CobolClock;
import com.carddemo.batch.utility.JobFiles;
import com.carddemo.batch.utility.KsdsImage;
import com.carddemo.batch.utility.Sysout;
import com.carddemo.batch.utility.SystemOfRecord;
import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.traceability.CobolSource;
import com.carddemo.dataloader.Dataset;
import com.carddemo.dataloader.Datasets;
import java.io.ByteArrayOutputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.time.LocalDateTime;
import java.time.ZoneId;
import java.time.format.DateTimeFormatter;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.batch.core.job.Job;
import org.springframework.batch.core.job.parameters.InvalidJobParametersException;
import org.springframework.batch.core.scope.context.ChunkContext;
import org.springframework.batch.core.step.StepContribution;
import org.springframework.batch.core.step.StepExecution;
import org.springframework.batch.infrastructure.repeat.RepeatStatus;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

/**
 * Job {@code CBIMPORT} (app/jcl/CBIMPORT.jcl), the branch-migration import. STEP01 runs CBIMPORT: EXPFILE (the
 * EXPORT.DATA KSDS as written by CBEXPORT, RECFM=F, LRECL 500, read in EXPORT-SEQUENCE-NUM order) is split by record
 * type into CUSTOUT (FB 500), ACCTOUT (FB 300), XREFOUT (FB 50), TRNXOUT (FB 350) and CARDOUT (FB 150); a record of
 * any other type writes an ERROUT line (FB 132). EXPFILE is opened INPUT and left unchanged; the outputs are
 * DISP=(NEW,CATLG,DELETE): written complete or deleted. EXPFILE is ASCII unless {@code --param=CODEPAGE=EBCDIC}
 * (cp037, a z/OS branch export); the outputs are always ASCII.
 */
@Configuration(proxyBeanMethods = false)
@CobolSource(program = "CBIMPORT")
public class CbImportJobConfiguration {

    public static final String JOB = "CBIMPORT";
    public static final String INPUT = "EXPFILE";
    static final List<String> OUTPUTS = List.of("CUSTOUT", "ACCTOUT", "XREFOUT", "TRNXOUT", "CARDOUT", "ERROUT");
    /** Output DD to table, in load order (parents first). */
    static final Map<String, Dataset.Table> TABLES = new LinkedHashMap<>();
    static final Map<String, Integer> LRECLS = Map.of("ACCTOUT", 300, "CUSTOUT", 500, "CARDOUT", 150,
            "XREFOUT", 50, "TRNXOUT", 350);
    private static final Logger log = LoggerFactory.getLogger(CbImportJobConfiguration.class);

    static {
        TABLES.put("ACCTOUT", Datasets.ACCOUNTS);
        TABLES.put("CUSTOUT", Datasets.CUSTOMERS);
        TABLES.put("CARDOUT", Datasets.CARDS);
        TABLES.put("XREFOUT", Datasets.CARD_XREF);
        TABLES.put("TRNXOUT", Datasets.TRANSACTIONS);
    }

    @Bean
    Job cbImportJob(JclJobs jcl, DatasetResolver resolver, SystemOfRecord tables) {
        return jcl.job(JOB)
                .validator(parameters -> {
                    jcl.requiredDds(INPUT).validate(parameters);
                    for (String dd : OUTPUTS) {
                        String reference = parameters.getString(BatchCommandLine.DD_PREFIX + dd);
                        if (reference == null || GdgCatalog.isRelativeReference(reference)) {
                            throw new InvalidJobParametersException("output DD " + dd + " must name a file");
                        }
                    }
                    ExportRecords.codePage(parameters);
                })
                .start(jcl.tasklet("STEP01", new Step01(resolver, tables)::execute).build())
                .build();
    }

    /** STEP01 EXEC PGM=CBIMPORT. */
    @CobolSource(program = "CBIMPORT")
    static final class Step01 {
        private final DatasetResolver resolver;
        private final SystemOfRecord tables;

        Step01(DatasetResolver resolver, SystemOfRecord tables) {
            this.resolver = resolver;
            this.tables = tables;
        }

        @CobolSource(program = "CBIMPORT", paragraph = "0000-MAIN-PROCESSING")
        RepeatStatus execute(StepContribution contribution, ChunkContext context)
                throws InvalidJobParametersException {
            StepExecution step = contribution.getStepExecution();
            Sysout.checkBinding(step);
            Sysout sysout = new Sysout(JOB);
            Map<String, Path> outputs = new LinkedHashMap<>();
            try {
                Import run = new Import(sysout, CobolClock.now(step));
                Path expfile = resolver.resolve(step, INPUT, null);
                for (String dd : OUTPUTS) {
                    outputs.put(dd, resolver.resolve(step, dd, null));
                }
                JobFiles.checkDistinct(Map.of(INPUT, expfile), outputs);
                outputs.values().forEach(JobFiles::delete);
                List<byte[]> records = run.initialize(expfile, ExportRecords.codePage(step.getJobParameters()));
                run.process(records);
                run.validate();
                try {
                    outputs.forEach((dd, path) -> abendOnFailure(sysout, "4000-FINALIZE", () -> {
                        JobFiles.write(path, run.data.get(dd).toByteArray());
                        return null;
                    }));
                } catch (RuntimeException e) {
                    outputs.values().forEach(JobFiles::deleteQuietly);
                    throw e;
                }
                try {
                    load(contribution, tables, run);
                } catch (RuntimeException e) {
                    // DISP=(NEW,CATLG,DELETE): an abend deletes the split datasets
                    outputs.values().forEach(JobFiles::deleteQuietly);
                    throw e;
                }
                run.finish();
                contribution.incrementWriteCount(run.read);
                return RepeatStatus.FINISHED;
            } finally {
                sysout.close(step);
            }
        }
    }

    /**
     * The imported records into the system of record, parents first: the branch's customers, accounts, cards,
     * cross-references and transactions become rows of the owning services' tables through their bulk loads. As REPRO
     * into a KSDS, a key already stored is not loaded and the step ends RC 8.
     */
    @CobolSource(program = "CBIMPORT", paragraph = "4000-FINALIZE")
    static void load(StepContribution contribution, SystemOfRecord tables, Import run) {
        int duplicates = 0;
        for (Map.Entry<String, Dataset.Table> target : TABLES.entrySet()) {
            int lrecl = LRECLS.get(target.getKey());
            List<byte[]> records = RecordFormat.FB.read(run.data.get(target.getKey()).toByteArray(), lrecl);
            SystemOfRecord.Result result = tables.load(target.getValue(), records);
            if (!result.duplicateKeys().isEmpty()) {
                // keys are card numbers for CARDOUT/XREFOUT: count only, the operator has EXPFILE
                log.warn("CBIMPORT {}: {} duplicate keys not loaded into {}", target.getKey(),
                        result.duplicateKeys().size(), target.getValue().qualified());
            }
            duplicates += result.duplicateKeys().size();
        }
        if (duplicates > 0) {
            ReturnCode.set(contribution, ReturnCode.ERROR);
        }
    }

    /** CBIMPORT's working storage: import date and time, statistics and the output record areas. */
    @CobolSource(program = "CBIMPORT")
    static final class Import {
        private final Sysout sysout;
        private final LocalDateTime now;
        final Map<String, ByteArrayOutputStream> data = new LinkedHashMap<>();
        long read;
        private long customers;
        private long accounts;
        private long xrefs;
        private long transactions;
        private long cards;
        private long errors;
        private long unknown;

        Import(Sysout sysout, LocalDateTime now) {
            this.sysout = sysout;
            this.now = now;
            OUTPUTS.forEach(dd -> data.put(dd, new ByteArrayOutputStream()));
        }

        /** 1000-INITIALIZE: start message, import date/time from FUNCTION CURRENT-DATE, 1100-OPEN-FILES. */
        @CobolSource(program = "CBIMPORT", paragraph = "1000-INITIALIZE")
        List<byte[]> initialize(Path expfile, CodePage codePage) {
            sysout.display("CBIMPORT: Starting Customer Data Import");
            byte[] bytes = abendOnFailure(sysout, "1100-OPEN-FILES", () -> JobFiles.read(INPUT, expfile));
            sysout.display("CBIMPORT: Import Date: " + now.format(DateTimeFormatter.ofPattern("yyyy-MM-dd")));
            sysout.display("CBIMPORT: Import Time: " + now.format(DateTimeFormatter.ofPattern("HH:mm:ss")));
            return abendOnFailure(sysout, "2100-READ-EXPORT-RECORD", () -> KsdsImage.keyOrder(
                    RecordFormat.FB.read(bytes, 500).stream()
                            .map(r -> ExportRecords.recode(r, codePage, CodePage.ASCII)).toList(), 27, 4));
        }

        /** 2000-PROCESS-EXPORT-FILE / 2200-PROCESS-RECORD-BY-TYPE: EVALUATE EXPORT-REC-TYPE. */
        @CobolSource(program = "CBIMPORT", paragraph = "2200-PROCESS-RECORD-BY-TYPE")
        void process(List<byte[]> records) {
            for (byte[] exp : records) {
                read++;
                switch ((char) (exp[0] & 0xFF)) {
                    case 'C' -> {
                        write("CUSTOUT", ImportRecords.customer(exp));
                        customers++;
                    }
                    case 'A' -> {
                        write("ACCTOUT", ImportRecords.account(exp));
                        accounts++;
                    }
                    case 'X' -> {
                        write("XREFOUT", ImportRecords.xref(exp));
                        xrefs++;
                    }
                    case 'T' -> {
                        write("TRNXOUT", ImportRecords.transaction(exp));
                        transactions++;
                    }
                    case 'D' -> {
                        write("CARDOUT", ImportRecords.card(exp));
                        cards++;
                    }
                    default -> unknown(exp);
                }
            }
        }

        private void write(String dd, byte[] record) {
            data.get(dd).writeBytes(record);
        }

        /**
         * 2700-PROCESS-UNKNOWN-RECORD / 2750-WRITE-ERROR: {@code timestamp|type|sequence|message} where the timestamp
         * is the 21-character FUNCTION CURRENT-DATE and the sequence keeps the low seven digits.
         */
        @CobolSource(program = "CBIMPORT", paragraph = "2700-PROCESS-UNKNOWN-RECORD")
        void unknown(byte[] exp) {
            unknown++;
            byte[] line = ImportRecords.spaces(132);
            put(line, 0, currentDate());
            line[26] = '|';
            line[27] = exp[0];
            line[28] = '|';
            ImportRecords.unsigned(java.math.BigDecimal.valueOf(ImportRecords.sequence(exp)), 7, line, 29);
            line[36] = '|';
            put(line, 37, "Unknown record type encountered");
            write("ERROUT", line);
            errors++;
        }

        /** FUNCTION CURRENT-DATE: YYYYMMDDHHMMSSss and the UTC offset (+hhmm). */
        private String currentDate() {
            String offset = ZoneId.systemDefault().getRules().getOffset(now).getId().replace(":", "");
            return now.format(DateTimeFormatter.ofPattern("yyyyMMddHHmmss"))
                    + String.format("%02d", now.getNano() / 10_000_000)
                    + ("Z".equals(offset) ? "+0000" : offset);
        }

        private static void put(byte[] line, int at, String text) {
            byte[] bytes = text.getBytes(StandardCharsets.ISO_8859_1);
            System.arraycopy(bytes, 0, line, at, bytes.length);
        }

        @CobolSource(program = "CBIMPORT", paragraph = "3000-VALIDATE-IMPORT")
        void validate() {
            sysout.display("CBIMPORT: Import validation completed");
            sysout.display("CBIMPORT: No validation errors detected");
        }

        @CobolSource(program = "CBIMPORT", paragraph = "4000-FINALIZE")
        void finish() {
            sysout.display("CBIMPORT: Import completed");
            sysout.display("CBIMPORT: Total Records Read: " + nine(read));
            sysout.display("CBIMPORT: Customers Imported: " + nine(customers));
            sysout.display("CBIMPORT: Accounts Imported: " + nine(accounts));
            sysout.display("CBIMPORT: XRefs Imported: " + nine(xrefs));
            sysout.display("CBIMPORT: Transactions Imported: " + nine(transactions));
            sysout.display("CBIMPORT: Cards Imported: " + nine(cards));
            sysout.display("CBIMPORT: Errors Written: " + nine(errors));
            sysout.display("CBIMPORT: Unknown Record Types: " + nine(unknown));
        }
    }

    static String nine(long value) {
        return String.format("%09d", value % 1_000_000_000L);
    }

    /** 9999-ABEND-PROGRAM: DISPLAY 'CBIMPORT: ABENDING PROGRAM', CALL 'CEE3ABD' (no ABCODE: U4038 in Java). */
    @CobolSource(program = "CBIMPORT", paragraph = "9999-ABEND-PROGRAM")
    static <T> T abendOnFailure(Sysout sysout, String paragraph, java.util.function.Supplier<T> operation) {
        try {
            return operation.get();
        } catch (BatchAbendException e) {
            throw e;
        } catch (RuntimeException e) {
            sysout.display("ERROR: " + paragraph + ": " + e.getMessage());
            sysout.display("CBIMPORT: ABENDING PROGRAM");
            throw new BatchAbendException(BatchAbendException.UNHANDLED_CONDITION, JOB, paragraph, e.getMessage(), e);
        }
    }
}
