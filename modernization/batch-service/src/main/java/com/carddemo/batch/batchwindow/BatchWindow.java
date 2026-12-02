package com.carddemo.batch.batchwindow;

import com.carddemo.common.traceability.CobolSource;
import com.carddemo.common.traceability.NoCobolSource;
import java.sql.Array;
import java.sql.Timestamp;
import java.time.Instant;
import java.util.Arrays;
import java.util.List;
import java.util.Set;
import java.util.TreeSet;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.jdbc.core.RowMapper;
import org.springframework.stereotype.Component;

/**
 * The batch window in {@code batch.batch_window}: CLOSEFIL's {@code CEMT SET FILE(x) CLOSED} commands become a row per
 * flow job instance naming the files it closed, and OPENFIL's {@code CEMT SET FILE(x) OPEN} delete that instance's
 * row. A file is closed while any row names it.
 */
@Component
@CobolSource(program = "CLOSEFIL")
@CobolSource(program = "OPENFIL")
public class BatchWindow {

    /** CLOSEFIL / OPENFIL ISFIN: the CICS files the batch window closes. CUSTDAT and CARDDAT stay open. */
    public static final List<String> FILES = List.of("TRANSACT", "CCXREF", "ACCTDAT", "CXACAIX", "USRSEC");

    /** One row: the job instance holding the window and the files it closed. */
    @NoCobolSource(reason = "Batch window row")
    public record Window(long jobInstanceId, String jobName, List<String> files, Instant closedAt) {
    }

    private static final RowMapper<Window> ROW = (rs, n) -> {
        Array files = rs.getArray("files");
        Timestamp closedAt = rs.getTimestamp("closed_at");
        return new Window(rs.getLong("job_instance_id"), rs.getString("job_name"),
                Arrays.asList((String[]) files.getArray()), closedAt.toInstant());
    };

    private final JdbcTemplate jdbc;

    public BatchWindow(JdbcTemplate jdbc) {
        this.jdbc = jdbc;
    }

    /** CLOSEFIL: {@code CEMT SET FILE(x) CLOSED} for each file; a restart of the instance closes them again. */
    @CobolSource(program = "CLOSEFIL")
    public void close(long jobInstanceId, String jobName, List<String> files) {
        jdbc.update(connection -> {
            var ps = connection.prepareStatement("insert into batch.batch_window (job_instance_id, job_name, files) "
                    + "values (?, ?, ?) on conflict (job_instance_id) do update set files = excluded.files, "
                    + "closed_at = now()");
            ps.setLong(1, jobInstanceId);
            ps.setString(2, jobName);
            ps.setArray(3, connection.createArrayOf("varchar", files.toArray()));
            return ps;
        });
    }

    /** OPENFIL: {@code CEMT SET FILE(x) OPEN}; only this instance's row is removed. */
    @CobolSource(program = "OPENFIL")
    public boolean open(long jobInstanceId) {
        return jdbc.update("delete from batch.batch_window where job_instance_id = ?", jobInstanceId) > 0;
    }

    /**
     * OPENFIL run as its own job: reopens what the standalone CLOSEFIL job instances closed. Windows held by a flow
     * (another job name) stay, so files a running flow needs closed remain closed.
     */
    @CobolSource(program = "OPENFIL")
    public int openStandalone(String closeJobName) {
        return jdbc.update("delete from batch.batch_window where job_name = ?", closeJobName);
    }

    /** The windows held, less those of an instance whose latest execution was marked ABANDONED. */
    public List<Window> windows() {
        return jdbc.query("select w.job_instance_id, w.job_name, w.files, w.closed_at from batch.batch_window w "
                + "where not exists (select 1 from batch.batch_job_execution e where e.job_instance_id = "
                + "w.job_instance_id and e.status = 'ABANDONED' and e.job_execution_id = (select max(x.job_execution_id) "
                + "from batch.batch_job_execution x where x.job_instance_id = w.job_instance_id)) "
                + "order by w.closed_at, w.job_instance_id", ROW);
    }

    /** The files some window holds closed. */
    public Set<String> closedFiles() {
        Set<String> closed = new TreeSet<>();
        windows().forEach(w -> closed.addAll(w.files()));
        return closed;
    }
}
