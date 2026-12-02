package com.carddemo.batch.framework;

import com.carddemo.common.traceability.NoCobolSource;
import java.sql.Connection;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.util.Set;
import javax.sql.DataSource;

/**
 * A PostgreSQL session advisory lock that two batch cycles cannot hold at once (the scheduler never starts a cycle
 * while the previous one runs). It is taken on its own connection before the cycle job launches and released when the
 * launch returns, or by PostgreSQL when the holding process dies.
 */
@NoCobolSource(reason = "Scheduler exclusivity: one batch cycle at a time")
public class BatchCycleLock {

    private final DataSource dataSource;
    private final Set<String> cycleJobs;

    public BatchCycleLock(DataSource dataSource, Set<String> cycleJobs) {
        this.dataSource = dataSource;
        this.cycleJobs = Set.copyOf(cycleJobs);
    }

    /** A held lock; closing it releases the lock. */
    @NoCobolSource(reason = "Scheduler exclusivity: the held cycle lock")
    public interface Held extends AutoCloseable {
        @Override
        void close();
    }

    /** Thrown when another cycle holds the lock. */
    @NoCobolSource(reason = "Scheduler exclusivity: a cycle refused while another runs")
    public static final class CycleRunningException extends RuntimeException {
        CycleRunningException(String message) {
            super(message);
        }
    }

    /** Takes the lock when {@code jobName} is a cycle job; a no-op hold for any other job. */
    public Held acquire(String jobName) {
        if (!cycleJobs.contains(jobName)) {
            return () -> { };
        }
        Connection connection = null;
        try {
            connection = dataSource.getConnection();
            connection.setAutoCommit(true);
            if (!call(connection, "select pg_try_advisory_lock(hashtext('carddemo.batch.cycle'))")) {
                connection.close();
                throw new CycleRunningException("another batch cycle holds the cycle lock: " + jobName
                        + " is not started while it runs");
            }
            Connection held = connection;
            return () -> {
                try (held) {
                    call(held, "select pg_advisory_unlock(hashtext('carddemo.batch.cycle'))");
                } catch (SQLException e) {
                    throw new IllegalStateException("releasing the batch cycle lock failed", e);
                }
            };
        } catch (SQLException e) {
            try {
                if (connection != null) {
                    connection.close();
                }
            } catch (SQLException suppressed) {
                e.addSuppressed(suppressed);
            }
            throw new IllegalStateException("taking the batch cycle lock failed", e);
        }
    }

    private static boolean call(Connection connection, String sql) throws SQLException {
        try (PreparedStatement statement = connection.prepareStatement(sql); ResultSet rs = statement.executeQuery()) {
            return rs.next() && rs.getBoolean(1);
        }
    }
}
