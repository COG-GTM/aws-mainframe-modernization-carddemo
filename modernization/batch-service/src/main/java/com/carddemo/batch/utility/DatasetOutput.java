package com.carddemo.batch.utility;

import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.batch.framework.GdgCatalog;
import com.carddemo.batch.framework.Generation;
import com.carddemo.common.traceability.CobolSource;
import java.nio.file.Path;
import org.springframework.batch.core.step.StepExecution;

/**
 * An output DD written whole by a tasklet: {@code base(+1)} (DISP=(NEW,CATLG,DELETE)) is allocated, written and
 * cataloged when the write succeeds, so a failed step leaves only a PENDING generation its restart rewrites; a plain
 * path ({@code --dd=NAME=path}) is replaced atomically.
 */
@CobolSource(program = "DEFGDGB", note = "DSN=base(+1),DISP=(NEW,CATLG,DELETE) written by a tasklet")
public final class DatasetOutput {

    private DatasetOutput() {
    }

    public static String reference(StepExecution step, String dd, String defaultReference) {
        String reference = step.getJobParameters().getString(BatchCommandLine.DD_PREFIX + dd, defaultReference);
        if (reference == null) {
            throw new IllegalStateException("DD " + dd + " is not bound (pass --dd=" + dd + "=...)");
        }
        return reference;
    }

    /** Returns the file written: the cataloged generation or the DD's path. */
    public static Path write(GdgCatalog catalog, StepExecution step, String dd, String defaultReference, byte[] data) {
        String reference = reference(step, dd, defaultReference);
        if (!GdgCatalog.isRelativeReference(reference)) {
            Path path = Path.of(reference);
            JobFiles.write(path, data);
            return path;
        }
        if (!reference.endsWith("(+1)")) {
            throw new IllegalStateException("output DD " + dd + " must be a new generation (+1): " + reference);
        }
        String base = reference.substring(0, reference.length() - 4);
        Generation generation = catalog.allocate(base, step.getJobExecution().getJobInstanceId(), step.getStepName(),
                dd);
        JobFiles.write(generation.path(), data);
        catalog.catalog(generation);
        return generation.path();
    }
}
