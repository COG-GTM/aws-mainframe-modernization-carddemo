package com.carddemo.batch.framework;

import com.carddemo.common.traceability.CobolSource;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Optional;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.jdbc.core.RowMapper;
import org.springframework.stereotype.Component;
import org.springframework.transaction.PlatformTransactionManager;
import org.springframework.transaction.TransactionDefinition;
import org.springframework.transaction.support.TransactionTemplate;

/**
 * GDG catalog in {@code batch.gdg_base} / {@code batch.dataset_generation} (architecture.md §11). Bases are the
 * DEFGDGB/DEFGDGD/DALYREJS definitions (Flyway seed, LIMIT and SCRATCH kept). A step allocates {@code (+1)} as a
 * {@code PENDING} file; it is cataloged when the step completes ({@code DISP=(NEW,CATLG,...)}), and the oldest
 * generation beyond LIMIT rolls off (SCRATCH deletes its file). Relative references resolve over cataloged
 * generations only: {@code (0)} newest, {@code (-1)} the one before; {@code (+1)} is the job instance's own new
 * generation, so a later step of the same job reads what an earlier one wrote.
 */
@Component
@CobolSource(program = "DEFGDGB")
@CobolSource(program = "DEFGDGD")
@CobolSource(program = "DALYREJS")
public class GdgCatalog {

    private static final Logger log = LoggerFactory.getLogger(GdgCatalog.class);
    private static final Pattern RELATIVE = Pattern.compile("([A-Z0-9@#$.]{1,35})\\((0|-[1-9][0-9]{0,2}|\\+1)\\)");
    private static final String COLUMNS = "g.id, g.base, g.generation, g.path, g.record_format, g.lrecl, g.status, "
            + "g.job_instance_id";
    private static final RowMapper<Generation> ROW = (rs, n) -> new Generation(rs.getLong(1), rs.getString(2),
            rs.getInt(3), Path.of(rs.getString(4)), RecordFormat.valueOf(rs.getString(5)), rs.getInt(6),
            Generation.Status.valueOf(rs.getString(7)), rs.getLong(8));

    private final JdbcTemplate jdbc;
    private final TransactionTemplate tx;
    private final TransactionTemplate pinTx;
    private final Path root;

    public GdgCatalog(JdbcTemplate jdbc, PlatformTransactionManager transactionManager,
                      @Value("${carddemo.batch.datasets-root}") Path root) {
        this.jdbc = jdbc;
        this.tx = new TransactionTemplate(transactionManager);
        this.pinTx = new TransactionTemplate(transactionManager);
        this.pinTx.setPropagationBehavior(TransactionDefinition.PROPAGATION_REQUIRES_NEW);
        this.root = root;
    }

    /** True when {@code reference} is a relative GDG reference such as {@code AWS.M2.CARDDEMO.SYSTRAN(+1)}. */
    public static boolean isRelativeReference(String reference) {
        return RELATIVE.matcher(reference).matches();
    }

    /**
     * {@code DSN=base(+1),DISP=(NEW,CATLG,DELETE)}: the job instance's new generation. A restart of the same instance
     * gets the generation its failed execution allocated, so a chunk step can resume writing it.
     */
    public Generation allocate(String base, long jobInstanceId, String stepName, String ddName) {
        return tx.execute(status -> {
            List<Object[]> bases = jdbc.query("select record_format, lrecl from batch.gdg_base where name = ? for update",
                    (rs, n) -> new Object[] {rs.getString(1), rs.getInt(2)}, base);
            if (bases.isEmpty()) {
                throw new IllegalStateException("GDG base " + base + " is not defined (DEFGDGB/DEFGDGD seed)");
            }
            Optional<Generation> own = ownGeneration(base, jobInstanceId);
            if (own.isPresent()) {
                return own.get();
            }
            int next = jdbc.queryForObject("select coalesce(max(generation), 0) + 1 from batch.dataset_generation "
                    + "where base = ?", Integer.class, base);
            Path path = root.resolve(base).resolve(String.format("G%04dV00", next)).toAbsolutePath();
            jdbc.update("insert into batch.dataset_generation (base, generation, status, path, record_format, lrecl, "
                    + "job_instance_id, step_name, dd_name) values (?, ?, 'PENDING', ?, ?, ?, ?, ?, ?)",
                    base, next, path.toString(), bases.get(0)[0], bases.get(0)[1], jobInstanceId, stepName, ddName);
            log.info("GDG {} G{} allocated for job instance {} step {} DD {}", base, String.format("%04dV00", next),
                    jobInstanceId, stepName, ddName);
            return ownGeneration(base, jobInstanceId).orElseThrow();
        });
    }

    /**
     * Catalogs a pending generation and rolls off the oldest cataloged generations beyond the base's LIMIT. SCRATCH
     * deletes their files only after the catalog change commits, so a rollback never leaves a row without its file.
     */
    public Generation catalog(Generation generation) {
        List<Path> scratched = new java.util.ArrayList<>();
        Generation cataloged = tx.execute(status -> {
            jdbc.queryForObject("select name from batch.gdg_base where name = ? for update", String.class,
                    generation.base());
            jdbc.update("update batch.dataset_generation set status = 'CATALOGED', cataloged_at = now() "
                    + "where id = ? and status = 'PENDING'", generation.id());
            List<Generation> expired = jdbc.query("select " + COLUMNS + " from batch.dataset_generation g "
                    + "join batch.gdg_base b on b.name = g.base where g.base = ? and g.status = 'CATALOGED' "
                    + "order by g.generation desc offset (select gdg_limit from batch.gdg_base where name = ?)",
                    ROW, generation.base(), generation.base());
            boolean scratch = Boolean.TRUE.equals(jdbc.queryForObject(
                    "select scratch from batch.gdg_base where name = ?", Boolean.class, generation.base()));
            for (Generation old : expired) {
                jdbc.update("update batch.dataset_generation set status = 'ROLLED_OFF' where id = ?", old.id());
                if (scratch) {
                    scratched.add(old.path());
                }
                log.info("GDG {} rolled off (LIMIT reached, {})", old.dsn(), scratch ? "SCRATCH" : "NOSCRATCH");
            }
            return byId(generation.id());
        });
        scratched.forEach(GdgCatalog::delete);
        log.info("GDG {} cataloged", cataloged.dsn());
        return cataloged;
    }

    /** {@code base(0)}, {@code base(-1)}, ...: the cataloged generation {@code -relative} steps back from the newest. */
    public Optional<Generation> resolve(String base, int relative) {
        if (relative > 0) {
            throw new IllegalArgumentException("only (0) and negative references resolve to cataloged generations");
        }
        return jdbc.query("select " + COLUMNS + " from batch.dataset_generation g where g.base = ? "
                + "and g.status = 'CATALOGED' order by g.generation desc offset ? limit 1", ROW, base, -relative)
                .stream().findFirst();
    }

    /** {@code base(+1)} as read by a later step of the job instance that allocated it. */
    public Optional<Generation> ownGeneration(String base, long jobInstanceId) {
        return jdbc.query("select " + COLUMNS + " from batch.dataset_generation g where g.base = ? "
                + "and g.job_instance_id = ? and g.status <> 'ROLLED_OFF'", ROW, base, jobInstanceId)
                .stream().findFirst();
    }

    /**
     * Resolves {@code BASE(0|-n|+1)} to its file. {@code (0)}/{@code (-n)} are resolved once per job instance and the
     * absolute generation is recorded in {@code batch.dataset_generation_use}, so a restart reads the same generation
     * its first execution started on, even if newer generations were cataloged in between.
     */
    public Path resolveReference(String reference, long jobInstanceId) {
        Matcher m = RELATIVE.matcher(reference);
        if (!m.matches()) {
            throw new IllegalArgumentException("not a relative GDG reference: " + reference);
        }
        String base = m.group(1);
        String rel = m.group(2);
        if (rel.equals("+1")) {
            return ownGeneration(base, jobInstanceId)
                    .orElseThrow(() -> new IllegalStateException(reference + " does not exist")).path();
        }
        // Own transaction: the pin must survive a rollback of the step that resolved it (e.g. a failed REPRO).
        Generation generation = pinTx.execute(status -> {
            List<Generation> pinned = jdbc.query("select " + COLUMNS + " from batch.dataset_generation_use u "
                    + "join batch.dataset_generation g on g.id = u.generation_id "
                    + "where u.job_instance_id = ? and u.reference = ?", ROW, jobInstanceId, reference);
            if (!pinned.isEmpty()) {
                return pinned.get(0);
            }
            Generation resolved = resolve(base, Integer.parseInt(rel))
                    .orElseThrow(() -> new IllegalStateException(reference + " does not exist"));
            jdbc.update("insert into batch.dataset_generation_use (job_instance_id, reference, generation_id) "
                    + "values (?, ?, ?)", jobInstanceId, reference, resolved.id());
            return resolved;
        });
        if (generation.status() == Generation.Status.ROLLED_OFF) {
            throw new IllegalStateException(reference + " resolved to " + generation.dsn()
                    + " for this job instance, which has since rolled off");
        }
        return generation.path();
    }

    public List<Generation> generations(String base) {
        return jdbc.query("select " + COLUMNS + " from batch.dataset_generation g where g.base = ? "
                + "order by g.generation", ROW, base);
    }

    private Generation byId(long id) {
        return jdbc.queryForObject("select " + COLUMNS + " from batch.dataset_generation g where g.id = ?", ROW, id);
    }

    /** Runs after the roll-off committed: a file that cannot be deleted is left as an orphan and logged. */
    private static void delete(Path path) {
        try {
            Files.deleteIfExists(path);
        } catch (IOException e) {
            log.warn("GDG scratch of {} failed; the generation is rolled off, delete the file by hand", path, e);
        }
    }
}
