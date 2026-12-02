package com.carddemo.batch.posttran;

import com.carddemo.batch.domain.DalytranInput;
import com.carddemo.batch.domain.DalytranInputRepository;
import com.carddemo.batch.framework.BatchAbendException;
import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.batch.framework.GdgCatalog;
import com.carddemo.batch.framework.Generation;
import com.carddemo.batch.framework.JclJobs;
import com.carddemo.batch.framework.RecordFormat;
import com.carddemo.batch.framework.ReturnCode;
import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.traceability.CobolSource;
import java.io.ByteArrayOutputStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Clock;
import java.time.LocalDateTime;
import java.time.format.DateTimeParseException;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Set;
import java.util.function.Supplier;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.batch.core.job.Job;
import org.springframework.batch.core.job.parameters.InvalidJobParametersException;
import org.springframework.batch.core.job.parameters.JobParameters;
import org.springframework.batch.core.scope.context.ChunkContext;
import org.springframework.batch.core.step.StepContribution;
import org.springframework.batch.core.step.StepExecution;
import org.springframework.batch.infrastructure.repeat.RepeatStatus;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.transaction.PlatformTransactionManager;
import org.springframework.transaction.TransactionDefinition;
import org.springframework.transaction.support.TransactionTemplate;

/**
 * POSTTRAN (app/jcl/POSTTRAN.jcl) STEP15 EXEC PGM=CBTRN02C as a service-backed Spring Batch job (architecture.md §5
 * C2). DALYTRAN is read from {@code batch.dalytran_input} (staged by data-loader; {@code --param=DALYTRAN-INSTANCE=}
 * names the staging job instance, default the data-loader's), in record order. XREFFILE/ACCTFILE reads and the
 * TCATBALF/ACCTFILE/TRANFILE writes go to account-service and transaction-service (ADR-0004), so the online services
 * see each post at once. Rejects are committed to {@code batch.dalytran_rejects} one by one; a restart reuses them and
 * replays already-posted TRAN-IDs without posting twice. DALYREJS (RECFM=F, 430; a path or {@code base(+1)}) is
 * written from the committed rejects once the loop ends. {@code --param=CODEPAGE=} (ASCII default, or EBCDIC) encodes
 * the reject trailer; {@code --param=CURRENT-DATE=} (ISO local date-time) fixes FUNCTION CURRENT-DATE, as
 * COB_CURRENT_DATE does for GnuCOBOL.
 */
@Configuration(proxyBeanMethods = false)
@CobolSource(program = "POSTTRAN")
@CobolSource(program = "CBTRN02C")
public class PostTranJobConfiguration {

    public static final String JOB = "POSTTRAN";
    public static final String CODEPAGE = "CODEPAGE";
    public static final String CURRENT_DATE = "CURRENT-DATE";
    public static final String DALYTRAN_INSTANCE = "DALYTRAN-INSTANCE";
    static final String STAGING_JOB_KEY = "data-loader:DALYTRAN.PS";

    @Bean
    Job postTranJob(JclJobs jcl, GdgCatalog catalog, PostingServices services, DalytranInputRepository inputs,
                    JdbcTemplate jdbc, PlatformTransactionManager transactionManager) {
        return jcl.job(JOB)
                .validator(parameters -> {
                    String dalyrejs = parameters.getString(BatchCommandLine.DD_PREFIX + "DALYREJS");
                    if (dalyrejs == null) {
                        throw new InvalidJobParametersException("output DD DALYREJS is not bound");
                    }
                    if (GdgCatalog.isRelativeReference(dalyrejs) && !dalyrejs.endsWith("(+1)")) {
                        throw new InvalidJobParametersException("DALYREJS must be a new generation (+1): " + dalyrejs);
                    }
                    if (parameters.getString(BatchCommandLine.DD_PREFIX + "DALYTRAN") != null) {
                        throw new InvalidJobParametersException("DALYTRAN is read from batch.dalytran_input: stage it "
                                + "with data-loader and pass " + DALYTRAN_INSTANCE + " instead of DD DALYTRAN");
                    }
                    try {
                        codePage(parameters);
                    } catch (IllegalArgumentException e) {
                        throw new InvalidJobParametersException(CODEPAGE + " must be ASCII or EBCDIC: "
                                + parameters.getString(CODEPAGE));
                    }
                    try {
                        clock(parameters);
                    } catch (DateTimeParseException e) {
                        throw new InvalidJobParametersException(CURRENT_DATE
                                + " must be an ISO local date-time (2022-07-18T00:00:00): "
                                + parameters.getString(CURRENT_DATE));
                    }
                    String instance = parameters.getString(DALYTRAN_INSTANCE);
                    if (instance != null && !instance.matches("[0-9]{1,18}")) {
                        throw new InvalidJobParametersException(DALYTRAN_INSTANCE + " must be a job instance id: "
                                + instance);
                    }
                })
                .start(jcl.tasklet("STEP15", new Step15(catalog, services, inputs, jdbc, transactionManager)::execute)
                        .build())
                .build();
    }

    static CodePage codePage(JobParameters parameters) {
        return CodePage.valueOf(parameters.getString(CODEPAGE, "ASCII").toUpperCase(Locale.ROOT));
    }

    /** FUNCTION CURRENT-DATE: the system clock, or a fixed one ({@code CURRENT-DATE}) that does not advance. */
    static Supplier<LocalDateTime> clock(JobParameters parameters) {
        String fixed = parameters.getString(CURRENT_DATE);
        if (fixed == null) {
            Clock system = Clock.systemDefaultZone();
            return () -> LocalDateTime.now(system);
        }
        LocalDateTime now = LocalDateTime.parse(fixed);
        return () -> now;
    }

    /** STEP15 EXEC PGM=CBTRN02C. */
    @CobolSource(program = "POSTTRAN")
    @CobolSource(program = "CBTRN02C")
    static final class Step15 {

        private static final Logger log = LoggerFactory.getLogger(Step15.class);
        private final GdgCatalog catalog;
        private final PostingServices services;
        private final DalytranInputRepository inputs;
        private final JdbcTemplate jdbc;
        private final TransactionTemplate ownTransaction;

        Step15(GdgCatalog catalog, PostingServices services, DalytranInputRepository inputs, JdbcTemplate jdbc,
               PlatformTransactionManager transactionManager) {
            this.catalog = catalog;
            this.services = services;
            this.inputs = inputs;
            this.jdbc = jdbc;
            this.ownTransaction = new TransactionTemplate(transactionManager);
            this.ownTransaction.setPropagationBehavior(TransactionDefinition.PROPAGATION_REQUIRES_NEW);
        }

        @CobolSource(program = "CBTRN02C", paragraph = "0000-DALYTRAN-OPEN",
                note = "opens, the PERFORM UNTIL END-OF-FILE loop, 9300-DALYREJS-CLOSE and RETURN-CODE")
        RepeatStatus execute(StepContribution contribution, ChunkContext context) {
            StepExecution step = contribution.getStepExecution();
            JobParameters parameters = step.getJobParameters();
            CodePage codePage = codePage(parameters);
            Supplier<LocalDateTime> clock = clock(parameters);
            String dalyrejs = parameters.getString(BatchCommandLine.DD_PREFIX + "DALYREJS");

            log.info("START OF EXECUTION OF PROGRAM CBTRN02C");
            long staging = abendOnFailure("0000-DALYTRAN-OPEN", () -> stagingInstance(parameters));
            Generation generation = abendOnFailure("0300-DALYREJS-OPEN", () -> openDalyrejs(step, dalyrejs));
            List<DalytranInput> rows = abendOnFailure("0000-DALYTRAN-OPEN",
                    () -> inputs.findAllByIdJobInstanceIdOrderByIdRecordSeqAsc(staging));
            Set<Integer> rejected = new HashSet<>(jdbc.queryForList(
                    "select record_seq from batch.dalytran_rejects where job_instance_id = ?", Integer.class, staging));
            PostTranPosting cbtrn02c = new PostTranPosting(services);
            long processed = 0;
            for (DalytranInput row : rows) {
                processed++;
                contribution.incrementReadCount();
                int seq = row.getId().getRecordSeq();
                if (rejected.contains(seq)) {
                    // committed by an earlier execution: 2500-WRITE-REJECT-REC is not repeated
                    contribution.incrementProcessSkipCount();
                    continue;
                }
                PostTranPosting.Validation validation = abendOnFailure("1500-VALIDATE-TRAN",
                        () -> cbtrn02c.process(staged(row), clock.get()));
                if (validation == null || validation.reason() == 0) {
                    contribution.incrementWriteCount(1);
                } else {
                    writeReject(staging, row, validation);
                    rejected.add(seq);
                    contribution.incrementProcessSkipCount();
                }
            }
            abendOnFailure("9300-DALYREJS-CLOSE", () -> {
                writeDalyrejs(generation, dalyrejs, staging, codePage);
                return null;
            });
            PostTranPosting.summary(processed, rejected.size()).forEach(log::info);
            log.info("END OF EXECUTION OF PROGRAM CBTRN02C");
            ReturnCode.set(contribution, rejected.isEmpty() ? 0 : 4);
            return RepeatStatus.FINISHED;
        }

        /** The staging job instance: {@code DALYTRAN-INSTANCE}, else the one data-loader stages DALYTRAN.PS under. */
        private long stagingInstance(JobParameters parameters) {
            String given = parameters.getString(DALYTRAN_INSTANCE);
            if (given != null) {
                long id = Long.parseLong(given);
                Integer known = jdbc.queryForObject("select count(*) from batch.batch_job_instance where "
                        + "job_instance_id = ? and job_name = ? and job_key like 'data-loader:%'", Integer.class, id,
                        JOB);
                if (known == null || known == 0) {
                    throw new IllegalStateException(DALYTRAN_INSTANCE + " " + id
                            + " is not a data-loader DALYTRAN staging instance");
                }
                return id;
            }
            List<Long> found = jdbc.queryForList("select job_instance_id from batch.batch_job_instance "
                    + "where job_name = ? and job_key = ?", Long.class, JOB, STAGING_JOB_KEY);
            if (found.isEmpty()) {
                throw new IllegalStateException("no DALYTRAN is staged (run data-loader first)");
            }
            return found.get(0);
        }

        @CobolSource(program = "CBTRN02C", paragraph = "1000-DALYTRAN-GET-NEXT")
        private static PostTranPosting.Staged staged(DalytranInput r) {
            return new PostTranPosting.Staged(r.getId().getRecordSeq(), r.getRawRecord(), r.getDalytranId(),
                    r.getTypeCd(), r.getCatCd(), r.getSource(), r.getDescription(), r.getAmt(), r.getMerchantId(),
                    r.getMerchantName(), r.getMerchantCity(), r.getMerchantZip(), r.getCardNum(), r.getOrigTs());
        }

        /** 2500-WRITE-REJECT-REC, committed at once so a restart neither repeats nor loses it. */
        @CobolSource(program = "CBTRN02C", paragraph = "2500-WRITE-REJECT-REC")
        private void writeReject(long staging, DalytranInput row, PostTranPosting.Validation validation) {
            abendOnFailure("2500-WRITE-REJECT-REC", () -> ownTransaction.execute(status -> jdbc.update(
                    "insert into batch.dalytran_rejects (job_instance_id, record_seq, reject_tran_data, fail_reason, "
                            + "fail_reason_desc) values (?, ?, ?, ?, ?) on conflict do nothing",
                    staging, row.getId().getRecordSeq(), row.getRawRecord(), (short) validation.reason(),
                    validation.description())));
        }

        /**
         * DALYREJS is allocated (a {@code (+1)} generation) or checked (a path) before anything is posted, so a bad
         * destination abends with nothing posted. A restart of the instance gets the same generation back.
         */
        @CobolSource(program = "CBTRN02C", paragraph = "0300-DALYREJS-OPEN")
        private Generation openDalyrejs(StepExecution step, String reference) {
            if (GdgCatalog.isRelativeReference(reference)) {
                if (!reference.endsWith("(+1)")) {
                    throw new IllegalStateException("DALYREJS must be a new generation (+1): " + reference);
                }
                return catalog.allocate(reference.substring(0, reference.indexOf('(')),
                        step.getJobExecution().getJobInstanceId(), step.getStepName(), "DALYREJS");
            }
            if (Files.isDirectory(Path.of(reference))) {
                throw new IllegalStateException("DALYREJS " + reference + " is a directory, not a data set");
            }
            return null;
        }

        /** DALYREJS from every committed reject of the staging instance, in record order, replaced as a whole. */
        @CobolSource(program = "CBTRN02C", paragraph = "9300-DALYREJS-CLOSE")
        private void writeDalyrejs(Generation generation, String reference, long staging, CodePage codePage) {
            List<byte[]> records = jdbc.query("select reject_tran_data, fail_reason, fail_reason_desc from "
                    + "batch.dalytran_rejects where job_instance_id = ? order by record_seq",
                    (rs, n) -> PostTranPosting.rejectRecord(rs.getBytes(1), rs.getInt(2), rs.getString(3), codePage),
                    staging);
            ByteArrayOutputStream data = new ByteArrayOutputStream();
            if (generation != null) {
                records.forEach(r -> data.writeBytes(generation.format().encode(r, generation.lrecl())));
                DatasetFiles.write(generation.path(), data.toByteArray());
                catalog.catalog(generation);
            } else {
                records.forEach(r -> data.writeBytes(RecordFormat.FB.encode(r, PostTranPosting.REJECT_LENGTH)));
                DatasetFiles.write(Path.of(reference), data.toByteArray());
            }
        }

        /** A failed operation PERFORMs 9999-ABEND-PROGRAM: MOVE 999 TO ABCODE, CALL 'CEE3ABD'. */
        @CobolSource(program = "CBTRN02C", paragraph = "9999-ABEND-PROGRAM")
        private static <T> T abendOnFailure(String paragraph, Supplier<T> operation) {
            try {
                return operation.get();
            } catch (BatchAbendException e) {
                throw e;
            } catch (PostingConflictException e) {
                throw new BatchAbendException(999, "CBTRN02C", "2900-WRITE-TRANSACTION-FILE", e.getMessage(), e);
            } catch (RuntimeException e) {
                throw new BatchAbendException(999, "CBTRN02C", paragraph, e.getMessage(), e);
            }
        }
    }
}
