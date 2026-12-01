package com.aws.carddemo.batch;

import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import org.springframework.batch.core.Job;
import org.springframework.batch.core.JobExecution;
import org.springframework.batch.core.JobParametersBuilder;
import org.springframework.batch.core.explore.JobExplorer;
import org.springframework.batch.core.launch.JobLauncher;
import org.springframework.stereotype.Service;

/** Submits jobs (the JCL SUBMIT / scheduler replacement) and reports their outcome. */
@Service
public class BatchJobService {

    /** Job name -> legacy JCL member / programs. */
    public static final Map<String, String> LEGACY_JOBS = Map.of(
            BatchJobsConfig.POST_TRANSACTIONS, "POSTTRAN.jcl / CBTRN02C - daily transaction posting",
            BatchJobsConfig.INTEREST_CALCULATION, "INTCALC.jcl / CBACT04C - interest calculation (param parmDate)",
            BatchJobsConfig.STATEMENTS, "CREASTMT.JCL / CBSTM03A+CBSTM03B - statement generation",
            BatchJobsConfig.TRANSACTION_REPORT, "TRANREPT.jcl / CBTRN03C - transaction report (startDate, endDate)",
            BatchJobsConfig.EXPORT, "CBEXPORT.jcl / CBEXPORT - export customer data (param file)",
            BatchJobsConfig.IMPORT, "CBIMPORT.jcl / CBIMPORT - import customer data (param file)",
            BatchJobsConfig.MASTER_FILE_LISTING, "READACCT/READCARD/READXREF/READCUST - master file listings");

    private final JobLauncher jobLauncher;
    private final JobExplorer jobExplorer;
    private final Map<String, Job> jobs;

    public BatchJobService(JobLauncher jobLauncher, JobExplorer jobExplorer, List<Job> jobList) {
        this.jobLauncher = jobLauncher;
        this.jobExplorer = jobExplorer;
        this.jobs = new LinkedHashMap<>();
        jobList.forEach(j -> jobs.put(j.getName(), j));
    }

    public Map<String, String> available() {
        Map<String, String> m = new LinkedHashMap<>();
        jobs.keySet().stream().sorted().forEach(n -> m.put(n, LEGACY_JOBS.getOrDefault(n, "")));
        return m;
    }

    /** Runs synchronously; a unique run timestamp makes every submission a new job instance. */
    public JobRunResponse run(String jobName, Map<String, String> params) throws Exception {
        Job job = jobs.get(jobName);
        if (job == null) {
            throw com.aws.carddemo.exception.CardDemoException.notFound("Unknown job: " + jobName);
        }
        JobParametersBuilder b = new JobParametersBuilder();
        if (params != null) {
            params.forEach(b::addString);
        }
        b.addLong("run.ts", System.currentTimeMillis());
        return JobRunResponse.of(jobLauncher.run(job, b.toJobParameters()));
    }

    public JobRunResponse execution(long executionId) {
        JobExecution e = jobExplorer.getJobExecution(executionId);
        if (e == null) {
            throw com.aws.carddemo.exception.CardDemoException.notFound("Job execution not found: " + executionId);
        }
        return JobRunResponse.of(e);
    }

    /** Status of the most recent execution of a job, or null if it never ran. */
    public String lastStatus(String jobName) {
        var instance = jobExplorer.getLastJobInstance(jobName);
        JobExecution last = instance == null ? null : jobExplorer.getLastJobExecution(instance);
        return last == null ? null : last.getStatus().name();
    }
}
