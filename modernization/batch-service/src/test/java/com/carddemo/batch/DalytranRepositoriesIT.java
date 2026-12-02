package com.carddemo.batch;

import static org.assertj.core.api.Assertions.assertThat;

import com.carddemo.batch.domain.DalytranInput;
import com.carddemo.batch.domain.DalytranInputRepository;
import com.carddemo.batch.domain.DalytranRecordId;
import com.carddemo.batch.domain.DalytranReject;
import com.carddemo.batch.domain.DalytranRejectRepository;
import com.carddemo.common.testsupport.CarddemoPostgres;
import java.nio.charset.StandardCharsets;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;

/** s3.2: DALYTRAN staging entities against the Flyway-built batch tables (ddl-auto=validate) and their finders. */
@SpringBootTest(webEnvironment = SpringBootTest.WebEnvironment.NONE)
class DalytranRepositoriesIT {

    private static final long JOB = 9002L;
    private static final long OTHER_JOB = 9003L;

    @DynamicPropertySource
    static void database(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "batch");
    }

    @Autowired
    JdbcTemplate jdbc;

    @Autowired
    DalytranInputRepository inputs;

    @Autowired
    DalytranRejectRepository rejects;

    @AfterEach
    void clear() {
        for (long job : new long[] {JOB, OTHER_JOB}) {
            jdbc.update("DELETE FROM dalytran_input WHERE job_instance_id = ?", job);
            jdbc.update("DELETE FROM batch_job_instance WHERE job_instance_id = ?", job);
        }
    }

    @BeforeEach
    void instances() {
        clear();
        for (long job : new long[] {JOB, OTHER_JOB}) {
            jdbc.update("INSERT INTO batch_job_instance (job_instance_id, version, job_name, job_key)"
                    + " VALUES (?, 0, 'POSTTRAN', ?)", job, "s3.2-repository-it-" + job);
        }
    }

    @Test
    void inputsAndRejectsComeBackInFileOrderPerJobInstance() {
        for (int seq : new int[] {3, 1, 2}) {
            inputs.save(input(JOB, seq));
        }
        inputs.save(input(OTHER_JOB, 1));
        rejects.save(reject(3, (short) 103, "TRANSACTION RECEIVED AFTER ACCT EXPIRATION"));
        rejects.save(reject(1, (short) 102, "OVERLIMIT TRANSACTION"));

        assertThat(inputs.findAllByIdJobInstanceIdOrderByIdRecordSeqAsc(JOB))
                .extracting(i -> i.getId().getRecordSeq()).containsExactly(1, 2, 3);
        DalytranInput first = inputs.findAllByIdJobInstanceIdOrderByIdRecordSeqAsc(JOB).get(0);
        assertThat(first.getRawRecord()).isEqualTo(record(1));
        assertThat(first.getProcTs()).hasSize(26);
        assertThat(rejects.findAllByIdJobInstanceIdOrderByIdRecordSeqAsc(JOB))
                .extracting(DalytranReject::getFailReason).containsExactly((short) 102, (short) 103);
        assertThat(rejects.findAllByIdJobInstanceIdOrderByIdRecordSeqAsc(OTHER_JOB)).isEmpty();
    }

    private static DalytranInput input(long job, int seq) {
        DalytranInput in = new DalytranInput(new DalytranRecordId(job, seq));
        in.setRawRecord(record(seq));
        in.setDalytranId(String.format("%016d", seq));
        in.setOrigTs("2022-06-10 09:15:00.000000");
        in.setProcTs("2022-06-10 09:15:00.000000");
        return in;
    }

    private static DalytranReject reject(int seq, short reason, String desc) {
        DalytranReject reject = new DalytranReject(new DalytranRecordId(JOB, seq));
        reject.setRejectTranData(record(seq));
        reject.setFailReason(reason);
        reject.setFailReasonDesc(desc);
        return reject;
    }

    private static byte[] record(int seq) {
        return String.format("%016d%-334s", seq, "").getBytes(StandardCharsets.US_ASCII);
    }
}
