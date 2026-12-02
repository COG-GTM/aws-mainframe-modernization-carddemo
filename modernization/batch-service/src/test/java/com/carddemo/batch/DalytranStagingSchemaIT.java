package com.carddemo.batch;

import static com.carddemo.batch.VsamFixtures.key;
import static com.carddemo.batch.VsamFixtures.money;
import static com.carddemo.batch.VsamFixtures.num;
import static com.carddemo.batch.VsamFixtures.records;
import static com.carddemo.batch.VsamFixtures.text;
import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;

import com.carddemo.common.testsupport.CarddemoPostgres;
import java.nio.charset.StandardCharsets;
import java.util.List;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.dao.DataIntegrityViolationException;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;

/** s3.1: DALYTRAN (CVTRA06Y) staging and the CBTRN02C DALYREJS reject record in the batch schema. */
@SpringBootTest(webEnvironment = SpringBootTest.WebEnvironment.NONE)
class DalytranStagingSchemaIT {

    private static final long JOB = 9001L;

    @DynamicPropertySource
    static void database(DynamicPropertyRegistry registry) {
        CarddemoPostgres.register(registry, "batch");
    }

    @Autowired
    JdbcTemplate jdbc;

    @AfterEach
    void clear() {
        jdbc.update("DELETE FROM dalytran_rejects WHERE job_instance_id = ?", JOB);
        jdbc.update("DELETE FROM dalytran_input WHERE job_instance_id = ?", JOB);
        jdbc.update("DELETE FROM batch_job_instance WHERE job_instance_id = ?", JOB);
    }

    @BeforeEach
    void stage() {
        clear();
        jdbc.update("INSERT INTO batch_job_instance (job_instance_id, version, job_name, job_key)"
                + " VALUES (?, 0, 'POSTTRAN', 's3.1-schema-it')", JOB);
        List<String> file = records("dailytran.txt");
        for (int i = 0; i < file.size(); i++) {
            String r = file.get(i);
            jdbc.update("INSERT INTO dalytran_input (job_instance_id, record_seq, raw_record, dalytran_id, type_cd,"
                    + " cat_cd, source, description, amt, merchant_id, merchant_name, merchant_city, merchant_zip,"
                    + " card_num, orig_ts, proc_ts) VALUES (?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?)",
                    JOB, i + 1, r.getBytes(StandardCharsets.US_ASCII), text(r, 0, 16), text(r, 16, 2),
                    num(r, 18, 4), text(r, 22, 10), text(r, 32, 100), money(r, 132, 11), num(r, 143, 9),
                    text(r, 152, 50), text(r, 202, 50), text(r, 252, 10), text(r, 262, 16),
                    r.substring(278, 304), r.substring(304, 330));
        }
    }

    @Test
    void flywayAppliesBatchMigrationsInOrder() {
        assertThat(jdbc.queryForList("SELECT version FROM flyway_schema_history WHERE success ORDER BY installed_rank",
                String.class)).containsExactly("1", "2", "4", "5", "6", "7", "8");
    }

    @Test
    void inputIsStagedInFileOrderWithTheOriginalBytes() {
        List<String> file = records("dailytran.txt");
        List<String> staged = jdbc.queryForList("SELECT convert_from(raw_record, 'SQL_ASCII') FROM dalytran_input"
                + " WHERE job_instance_id = ? ORDER BY record_seq", String.class, JOB);
        assertThat(staged).isEqualTo(file);
        assertThat(jdbc.queryForList("SELECT dalytran_id FROM dalytran_input WHERE job_instance_id = ?"
                + " ORDER BY record_seq", String.class, JOB)).isEqualTo(file.stream().map(r -> key(r, 0, 16)).toList());
    }

    @Test
    void rejectCopiesTheInputRecordAndTheValidationTrailer() {
        jdbc.update("INSERT INTO dalytran_rejects (job_instance_id, record_seq, reject_tran_data, fail_reason,"
                + " fail_reason_desc) SELECT job_instance_id, record_seq, raw_record, 100, 'INVALID CARD NUMBER FOUND'"
                + " FROM dalytran_input WHERE job_instance_id = ? AND record_seq = 7", JOB);
        String rejectRecord = jdbc.queryForObject("SELECT convert_from(reject_tran_data, 'SQL_ASCII')"
                + " || lpad(fail_reason::text, 4, '0') || rpad(coalesce(fail_reason_desc, ''), 76)"
                + " FROM dalytran_rejects WHERE job_instance_id = ? AND record_seq = 7", String.class, JOB);
        assertThat(rejectRecord).hasSize(430).startsWith(records("dailytran.txt").get(6))
                .endsWith("0100INVALID CARD NUMBER FOUND" + " ".repeat(51));
    }

    @Test
    void undecodableNumericsStageAsNullAndCanStillBeRejected() {
        String bad = records("dailytran.txt").get(0);
        bad = bad.substring(0, 18) + "AB12" + bad.substring(22, 132) + "XXXXXXXXXXX" + "NOTNUMBER" + bad.substring(152);
        jdbc.update("INSERT INTO dalytran_input (job_instance_id, record_seq, raw_record, dalytran_id, cat_cd, amt,"
                + " merchant_id, card_num, orig_ts, proc_ts) VALUES (?, 9999, ?, ?, NULL, NULL, NULL, ?, ?, ?)",
                JOB, bad.getBytes(StandardCharsets.US_ASCII), text(bad, 0, 16), text(bad, 262, 16),
                bad.substring(278, 304), bad.substring(304, 330));
        jdbc.update("INSERT INTO dalytran_rejects (job_instance_id, record_seq, reject_tran_data, fail_reason,"
                + " fail_reason_desc) SELECT job_instance_id, record_seq, raw_record, 100, 'INVALID CARD NUMBER FOUND'"
                + " FROM dalytran_input WHERE job_instance_id = ? AND record_seq = 9999", JOB);
        assertThat(jdbc.queryForObject("SELECT convert_from(reject_tran_data, 'SQL_ASCII') FROM dalytran_rejects"
                + " WHERE job_instance_id = ? AND record_seq = 9999", String.class, JOB)).isEqualTo(bad);
    }

    @Test
    void stagingConstraintsHold() {
        assertThatThrownBy(() -> jdbc.update("INSERT INTO dalytran_rejects VALUES (?, 999, ?, 100, NULL)",
                JOB, new byte[350])).isInstanceOf(DataIntegrityViolationException.class);
        assertThatThrownBy(() -> jdbc.update("UPDATE dalytran_input SET raw_record = ? WHERE job_instance_id = ?"
                + " AND record_seq = 1", new byte[349], JOB)).isInstanceOf(DataIntegrityViolationException.class);
        assertThatThrownBy(() -> jdbc.update("INSERT INTO dalytran_input (job_instance_id, record_seq, raw_record,"
                + " cat_cd, amt, merchant_id, orig_ts, proc_ts) VALUES (424242, 1, ?, 0, 0, 0, '', '')",
                new byte[350])).isInstanceOf(DataIntegrityViolationException.class);
    }
}
