package com.aws.carddemo.batch;

import java.time.LocalDateTime;
import java.nio.file.Files;
import com.aws.carddemo.config.BatchProperties;
import com.aws.carddemo.domain.Transaction;
import com.aws.carddemo.seed.CopybookParsers;
import com.aws.carddemo.seed.RecordFileReader;
import com.aws.carddemo.seed.RecordFormat;
import com.aws.carddemo.service.DataExportService;
import com.aws.carddemo.service.InterestCalculationService;
import com.aws.carddemo.service.PostingResult;
import com.aws.carddemo.service.StatementService;
import com.aws.carddemo.service.TransactionPostingService;
import com.aws.carddemo.service.TransactionReportService;
import com.aws.carddemo.util.PrivateFiles;
import java.io.IOException;
import java.nio.file.Path;
import java.time.LocalDate;
import java.util.List;
import org.springframework.batch.core.ExitStatus;
import org.springframework.batch.core.Job;
import org.springframework.batch.core.Step;
import org.springframework.batch.core.StepExecution;
import org.springframework.batch.core.StepExecutionListener;
import org.springframework.batch.core.configuration.annotation.StepScope;
import org.springframework.batch.core.job.builder.JobBuilder;
import org.springframework.batch.core.repository.JobRepository;
import org.springframework.batch.core.step.builder.StepBuilder;
import org.springframework.batch.core.step.tasklet.Tasklet;
import org.springframework.batch.item.ItemWriter;
import org.springframework.batch.item.support.ListItemReader;
import org.springframework.batch.repeat.RepeatStatus;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.core.io.FileSystemResource;
import org.springframework.transaction.PlatformTransactionManager;

/** JCL job streams re-expressed as Spring Batch jobs. */
@Configuration
public class BatchJobsConfig {

    public static final String POST_TRANSACTIONS = "postTransactionsJob";
    public static final String INTEREST_CALCULATION = "interestCalculationJob";
    public static final String STATEMENTS = "statementJob";
    public static final String TRANSACTION_REPORT = "transactionReportJob";
    public static final String EXPORT = "exportJob";
    public static final String IMPORT = "importJob";
    public static final String MASTER_FILE_LISTING = "masterFileListingJob";
    public static final ExitStatus COMPLETED_WITH_REJECTS = new ExitStatus("COMPLETED_WITH_REJECTS",
            "Daily transactions rejected (CBTRN02C RETURN-CODE 4)");
    static final String REJECTS = "rejects";
    static final String POSTED = "posted";

    private final JobRepository jobRepository;
    private final PlatformTransactionManager txManager;
    private final BatchProperties props;

    public BatchJobsConfig(JobRepository jobRepository, PlatformTransactionManager txManager, BatchProperties props) {
        this.jobRepository = jobRepository;
        this.txManager = txManager;
        this.props = props;
    }

    // ---- POSTTRAN.jcl : CBTRN02C --------------------------------------------------------------

    @Bean
    @StepScope
    public ListItemReader<Transaction> dailyTransactionReader(
            @Value("#{jobParameters['inputFile']}") String inputFile,
            @Value("#{jobParameters['format']}") String format) throws IOException {
        String location = inputFile == null || inputFile.isBlank() ? props.dailyTransactionFile() : inputFile;
        // Only local regular files: a file: URL with a host or a UNC path could be fetched remotely.
        String path = location.startsWith("file:") ? location.substring("file:".length()) : location;
        if (path.startsWith("///")) {
            path = path.substring(2);
        }
        if (path.startsWith("//") || path.startsWith("\\\\") || path.matches("^[A-Za-z][A-Za-z0-9+.-]+:.*")
                || !Files.isRegularFile(Path.of(path))) {
            throw new IllegalArgumentException("inputFile must be a local file path: " + location);
        }
        RecordFormat fmt = format == null || format.isBlank() ? RecordFormat.ASCII
                : RecordFormat.valueOf(format.toUpperCase());
        List<Transaction> records = RecordFileReader.read(new FileSystemResource(path), fmt,
                CopybookParsers.TRAN_LEN).stream().map(CopybookParsers::transaction).toList();
        return new ListItemReader<>(records);
    }

    @Bean
    @StepScope
    public ItemWriter<Transaction> postingWriter(TransactionPostingService posting,
                                                 @Value("#{stepExecution}") StepExecution stepExecution) {
        return chunk -> {
            var ctx = stepExecution.getExecutionContext();
            for (Transaction daily : chunk) {
                PostingResult r = posting.process(daily, stepExecution.getJobExecutionId());
                String key = r.posted() ? POSTED : REJECTS;
                ctx.putInt(key, ctx.getInt(key, 0) + 1);
            }
        };
    }

    @Bean
    public Step postTransactionsStep(ListItemReader<Transaction> dailyTransactionReader,
                                     ItemWriter<Transaction> postingWriter) {
        return new StepBuilder("postTransactionsStep", jobRepository)
                .<Transaction, Transaction>chunk(50, txManager)
                .reader(dailyTransactionReader)
                .writer(postingWriter)
                .listener(new StepExecutionListener() {
                    @Override
                    public ExitStatus afterStep(StepExecution se) {
                        return se.getExecutionContext().getInt(REJECTS, 0) > 0 && se.getExitStatus().getExitCode()
                                .equals(ExitStatus.COMPLETED.getExitCode()) ? COMPLETED_WITH_REJECTS : null;
                    }
                })
                .build();
    }

    @Bean
    public Job postTransactionsJob(Step postTransactionsStep) {
        return new JobBuilder(POST_TRANSACTIONS, jobRepository).start(postTransactionsStep).build();
    }

    // ---- INTCALC.jcl : CBACT04C ---------------------------------------------------------------

    @Bean
    @StepScope
    public Tasklet interestTasklet(InterestCalculationService service,
                                   @Value("#{jobParameters['parmDate']}") String parmDate) {
        return (contribution, chunkContext) -> {
            String date = parmDate == null || parmDate.isBlank() ? LocalDate.now().toString() : parmDate;
            var s = service.run(date);
            var ctx = contribution.getStepExecution().getExecutionContext();
            ctx.putInt("recordsRead", s.recordsRead());
            ctx.putInt("accountsUpdated", s.accountsUpdated());
            ctx.putInt("interestTransactions", s.interestTransactions());
            ctx.putString("totalInterest", s.totalInterest().toPlainString());
            contribution.incrementReadCount();
            return RepeatStatus.FINISHED;
        };
    }

    @Bean
    public Job interestCalculationJob(Tasklet interestTasklet) {
        return new JobBuilder(INTEREST_CALCULATION, jobRepository)
                .start(new StepBuilder("interestCalculationStep", jobRepository).tasklet(interestTasklet, txManager)
                        .build())
                .build();
    }

    // ---- CREASTMT.JCL : CBSTM03A / CBSTM03B --------------------------------------------------

    @Bean
    public Job statementJob(StatementService service) {
        Tasklet t = (contribution, chunkContext) -> {
            var r = service.generate(Path.of(props.outputDir()));
            var ctx = contribution.getStepExecution().getExecutionContext();
            ctx.putInt("statements", r.statements());
            ctx.putString("textFile", r.textFile().toString());
            ctx.putString("htmlFile", r.htmlFile().toString());
            return RepeatStatus.FINISHED;
        };
        return new JobBuilder(STATEMENTS, jobRepository)
                .start(new StepBuilder("createStatementsStep", jobRepository).tasklet(t, txManager).build())
                .build();
    }

    // ---- TRANREPT.jcl : CBTRN03C --------------------------------------------------------------

    @Bean
    @StepScope
    public Tasklet transactionReportTasklet(TransactionReportService service,
                                            @Value("#{jobParameters['startDate']}") String startDate,
                                            @Value("#{jobParameters['endDate']}") String endDate) {
        return (contribution, chunkContext) -> {
            // TRANREPT writes a new GDG generation per run; keep one report file per job execution.
            String name = String.format("TRANREPT.D%s.G%04dV00.txt",
                    LocalDateTime.now().format(java.time.format.DateTimeFormatter.ofPattern("yyyyMMddHHmmss")),
                    contribution.getStepExecution().getJobExecutionId());
            var r = service.generate(startDate, endDate, Path.of(props.outputDir()), name);
            var ctx = contribution.getStepExecution().getExecutionContext();
            ctx.putInt("transactions", r.transactions());
            ctx.putString("grandTotal", r.grandTotal().toPlainString());
            ctx.putString("reportFile", r.reportFile().toString());
            return RepeatStatus.FINISHED;
        };
    }

    @Bean
    public Job transactionReportJob(Tasklet transactionReportTasklet) {
        return new JobBuilder(TRANSACTION_REPORT, jobRepository)
                .start(new StepBuilder("transactionReportStep", jobRepository)
                        .tasklet(transactionReportTasklet, txManager).build())
                .build();
    }

    // ---- CBEXPORT / CBIMPORT / READ* utilities -------------------------------------------------

    @Bean
    @StepScope
    public Tasklet exportTasklet(DataExportService service, @Value("#{jobParameters['file']}") String file) {
        return (contribution, chunkContext) -> {
            Path path = PrivateFiles.confined(Path.of(props.outputDir()),
                    file == null || file.isBlank() ? "EXPORT.DATA.jsonl" : file);
            service.export(path).forEach((k, v) -> contribution.getStepExecution().getExecutionContext().putInt(k, v));
            contribution.getStepExecution().getExecutionContext().putString("file", path.toString());
            return RepeatStatus.FINISHED;
        };
    }

    @Bean
    public Job exportJob(Tasklet exportTasklet) {
        return new JobBuilder(EXPORT, jobRepository)
                .start(new StepBuilder("exportStep", jobRepository).tasklet(exportTasklet, txManager).build())
                .build();
    }

    @Bean
    @StepScope
    public Tasklet importTasklet(DataExportService service, @Value("#{jobParameters['file']}") String file) {
        return (contribution, chunkContext) -> {
            Path path = PrivateFiles.confined(Path.of(props.outputDir()),
                    file == null || file.isBlank() ? "EXPORT.DATA.jsonl" : file);
            service.importFile(path).forEach((k, v) ->
                    contribution.getStepExecution().getExecutionContext().putInt(k, v));
            return RepeatStatus.FINISHED;
        };
    }

    @Bean
    public Job importJob(Tasklet importTasklet) {
        return new JobBuilder(IMPORT, jobRepository)
                .start(new StepBuilder("importStep", jobRepository).tasklet(importTasklet, txManager).build())
                .build();
    }

    @Bean
    public Job masterFileListingJob(DataExportService service) {
        Tasklet t = (contribution, chunkContext) -> {
            service.listMasterFiles(Path.of(props.outputDir()))
                    .forEach((k, v) -> contribution.getStepExecution().getExecutionContext().putInt(k, v));
            return RepeatStatus.FINISHED;
        };
        return new JobBuilder(MASTER_FILE_LISTING, jobRepository)
                .start(new StepBuilder("listMasterFilesStep", jobRepository).tasklet(t, txManager).build())
                .build();
    }
}
