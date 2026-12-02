package com.carddemo.batch.framework;

import com.carddemo.common.traceability.NoCobolSource;
import java.nio.file.Path;
import org.springframework.batch.core.step.StepExecution;
import org.springframework.stereotype.Component;

/**
 * Resolves an input DD: the {@code --dd=NAME=...} binding of the launch, else the job's default; a value is either a
 * relative GDG reference ({@code BASE(0)}, {@code BASE(-1)}, {@code BASE(+1)}) or a file path.
 */
@Component
@NoCobolSource(reason = "JCL DD statement resolution (catalog lookup)")
public class DatasetResolver {

    private final GdgCatalog catalog;

    public DatasetResolver(GdgCatalog catalog) {
        this.catalog = catalog;
    }

    public Path resolve(StepExecution step, String ddName, String defaultReference) {
        String reference = step.getJobParameters().getString(BatchCommandLine.DD_PREFIX + ddName, defaultReference);
        if (reference == null) {
            throw new IllegalStateException("DD " + ddName + " is not bound (pass --dd=" + ddName + "=...)");
        }
        if (GdgCatalog.isRelativeReference(reference)) {
            return catalog.resolveReference(reference, step.getJobExecution().getJobInstanceId());
        }
        return Path.of(reference);
    }
}
