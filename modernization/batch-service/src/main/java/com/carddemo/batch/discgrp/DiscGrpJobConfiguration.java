package com.carddemo.batch.discgrp;

import com.carddemo.batch.framework.ClusterStore;
import com.carddemo.batch.framework.Idcams;
import com.carddemo.batch.framework.JclJobs;
import com.carddemo.batch.framework.RecordFormat;
import com.carddemo.batch.utility.SystemOfRecord;
import com.carddemo.common.traceability.CobolSource;
import com.carddemo.dataloader.Datasets;
import java.util.List;
import org.springframework.batch.core.job.Job;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

/**
 * Job {@code DISCGRP} (app/jcl/DISCGRP.jcl), the disclosure-group refresh:
 * <pre>
 * STEP05 IDCAMS DELETE AWS.M2.CARDDEMO.DISCGRP.VSAM.KSDS  -> transaction.disclosure_groups emptied
 * STEP10 IDCAMS DEFINE CLUSTER                            -> no-op (the table exists)
 * STEP15 IDCAMS REPRO DISCGRP.PS -> DISCGRP.VSAM.KSDS     -> transaction-service bulk load (DD DISCGRP, LRECL 50)
 * </pre>
 * The table is written only through transaction-service's {@code /internal/v1} bulk loads (ADR-0004). An empty
 * DISCGRP.PS ends STEP15 RC 4, as IDCAMS reports no records processed.
 */
@Configuration(proxyBeanMethods = false)
@CobolSource(program = "DISCGRP")
public class DiscGrpJobConfiguration {

    public static final String JOB = "DISCGRP";
    static final int LRECL = 50;

    @Bean
    Job discGrpJob(JclJobs jcl, Idcams idcams, SystemOfRecord tables) {
        ClusterStore cluster = new DisclosureGroups(tables);
        return jcl.job(JOB)
                .validator(jcl.requiredDds("DISCGRP"))
                .start(idcams.deleteDefine("STEP05", cluster))
                .next(idcams.noOp("STEP10", "DEFINE CLUSTER AWS.M2.CARDDEMO.DISCGRP.VSAM.KSDS",
                        "transaction-service Flyway table transaction.disclosure_groups"))
                .next(idcams.repro("STEP15", "DISCGRP", null, RecordFormat.LS, LRECL, cluster))
                .build();
    }

    /** AWS.M2.CARDDEMO.DISCGRP.VSAM.KSDS: transaction.disclosure_groups through transaction-service. */
    @CobolSource(program = "DISCGRP", note = "DISCGRP.VSAM.KSDS (CVTRA02Y)")
    record DisclosureGroups(SystemOfRecord tables) implements ClusterStore {

        @Override
        public String name() {
            return Datasets.DISCLOSURE_GROUPS.qualified();
        }

        @Override
        public void truncate() {
            tables.truncate(Datasets.DISCLOSURE_GROUPS);
        }

        @Override
        public long load(List<byte[]> records) {
            SystemOfRecord.Result result = tables.load(Datasets.DISCLOSURE_GROUPS, records);
            if (!result.duplicateKeys().isEmpty()) {
                // the bulk load committed the other keys: empty the cluster again so a restart of STEP15 with a
                // corrected DISCGRP.PS loads into the empty cluster STEP05 left
                tables.truncate(Datasets.DISCLOSURE_GROUPS);
                throw new IllegalStateException("REPRO DISCGRP: " + result.duplicateKeys().size()
                        + " duplicate keys in DISCGRP.PS");
            }
            return result.inserted();
        }

        @Override
        public List<byte[]> unload() {
            throw new UnsupportedOperationException("DISCGRP.VSAM.KSDS is read by INTCALC from its DD");
        }
    }
}
