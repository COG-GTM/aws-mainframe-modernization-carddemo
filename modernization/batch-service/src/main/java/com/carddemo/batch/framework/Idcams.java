package com.carddemo.batch.framework;

import com.carddemo.common.traceability.NoCobolSource;
import java.nio.file.Files;
import java.util.List;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.batch.core.step.Step;
import org.springframework.batch.infrastructure.repeat.RepeatStatus;
import org.springframework.stereotype.Component;

/**
 * IDCAMS steps as steps of a job; every IDCAMS step of the 38 JCL members is mapped in docs/migration/jcl-mapping.md.
 * Each step runs in one transaction, so a failed REPRO leaves the target as it was and the restart repeats it.
 */
@Component
@NoCobolSource(reason = "IDCAMS utility (DELETE/DEFINE/REPRO), not a COBOL program")
public class Idcams {

    private static final Logger log = LoggerFactory.getLogger(Idcams.class);

    private final JclJobs jobs;
    private final DatasetResolver resolver;

    public Idcams(JclJobs jobs, DatasetResolver resolver) {
        this.jobs = jobs;
        this.resolver = resolver;
    }

    /** DEFINE GDG / AIX / PATH, BLDINDEX and similar: replaced by Flyway DDL or the catalog; RC 0. */
    public Step noOp(String jclStep, String command, String replacedBy) {
        return jobs.tasklet(jclStep, (contribution, context) -> {
            log.info("IDCAMS {} {}: no-op, replaced by {}", jclStep, command, replacedBy);
            ReturnCode.set(contribution, ReturnCode.NORMAL);
            return RepeatStatus.FINISHED;
        }).build();
    }

    /** DELETE + DEFINE CLUSTER: the cluster is recreated empty. */
    public Step deleteDefine(String jclStep, ClusterStore cluster) {
        return jobs.tasklet(jclStep, (contribution, context) -> {
            cluster.truncate();
            log.info("IDCAMS {} DELETE/DEFINE {}: truncated", jclStep, cluster.name());
            ReturnCode.set(contribution, ReturnCode.NORMAL);
            return RepeatStatus.FINISHED;
        }).build();
    }

    /**
     * REPRO INFILE(ddName) OUTFILE(cluster): copies the input DD in order. An empty input copies nothing and ends
     * with RC 4, as IDCAMS reports "no records processed".
     */
    public Step repro(String jclStep, String ddName, String defaultReference, RecordFormat format, int lrecl,
                      ClusterStore cluster) {
        return jobs.tasklet(jclStep, (contribution, context) -> {
            var step = contribution.getStepExecution();
            List<byte[]> records = format.read(Files.readAllBytes(resolver.resolve(step, ddName, defaultReference)),
                    lrecl);
            long loaded = cluster.load(records);
            contribution.incrementWriteCount(loaded);
            int rc = loaded == 0 ? ReturnCode.WARNING : ReturnCode.NORMAL;
            ReturnCode.set(contribution, rc);
            log.info("IDCAMS {} REPRO DD {} -> {}: {} records, RC={}", jclStep, ddName, cluster.name(), loaded, rc);
            return RepeatStatus.FINISHED;
        }).build();
    }
}
