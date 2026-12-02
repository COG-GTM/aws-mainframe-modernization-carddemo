package com.carddemo.batch.utility;

import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.batch.framework.GdgCatalog;
import com.carddemo.common.traceability.NoCobolSource;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.batch.core.step.StepExecution;

/**
 * {@code //SYSOUT DD SYSOUT=*}: what a program DISPLAYs, one line per DISPLAY as GnuCOBOL writes it (bytes as held,
 * trailing spaces kept, LF). Each line is logged; with {@code --dd=SYSOUT=path} the lines are also written to that file
 * when the step ends, normally or by abend (the golden set compares it with the COBOL program's stdout).
 */
@NoCobolSource(reason = "SYSOUT spool of a batch step")
public final class Sysout {

    public static final String DD = "SYSOUT";
    private static final Logger log = LoggerFactory.getLogger(Sysout.class);

    private final String program;
    private final ByteArrayOutputStream lines = new ByteArrayOutputStream();

    public Sysout(String program) {
        this.program = program;
    }

    public void display(String text) {
        display(text.getBytes(StandardCharsets.ISO_8859_1));
    }

    public void display(byte[] bytes) {
        lines.writeBytes(bytes);
        lines.write('\n');
        log.debug("{} SYSOUT: {}", program, new String(bytes, StandardCharsets.ISO_8859_1).stripTrailing());
    }

    public byte[] bytes() {
        return lines.toByteArray();
    }

    /** Writes the spool to the SYSOUT DD if one is bound. */
    public void close(StepExecution step) {
        Path sysout = checkBinding(step);
        if (sysout != null) {
            JobFiles.write(sysout, bytes());
        }
    }

    /**
     * The bound SYSOUT file (null: none), refused if another DD names the same file. A step that changes the system
     * of record calls it before its first write, so a bad binding fails the step before anything is committed.
     */
    public static Path checkBinding(StepExecution step) {
        String reference = step.getJobParameters().getString(BatchCommandLine.DD_PREFIX + DD);
        if (reference == null) {
            return null;
        }
        Path sysout = canonical(reference);
        step.getJobParameters().parameters().forEach(parameter -> {
            String name = parameter.name();
            if (name.startsWith(BatchCommandLine.DD_PREFIX) && !name.equals(BatchCommandLine.DD_PREFIX + DD)
                    && parameter.value() instanceof String other && !GdgCatalog.isRelativeReference(other)
                    && canonical(other).equals(sysout)) {
                throw new IllegalStateException("SYSOUT and " + name.substring(BatchCommandLine.DD_PREFIX.length())
                        + " name the same dataset " + sysout);
            }
        });
        return sysout;
    }

    /**
     * The file a DD names: its deepest existing ancestor resolved as the file system resolves it (symbolic links
     * before {@code ..}), then the not-yet-created rest.
     */
    private static Path canonical(String reference) {
        Path path = Path.of(reference).toAbsolutePath();
        Path existing = path;
        while (existing != null && !Files.exists(existing)) {
            existing = existing.getParent();
        }
        if (existing == null) {
            return path.normalize();
        }
        try {
            return existing.toRealPath().resolve(existing.relativize(path)).normalize();
        } catch (IOException e) {
            return path.normalize();
        }
    }
}
