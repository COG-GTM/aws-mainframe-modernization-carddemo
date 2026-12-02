package com.carddemo.batch.tranrept;

import com.carddemo.batch.framework.BatchCommandLine;
import com.carddemo.batch.framework.DatasetResolver;
import com.carddemo.batch.framework.GdgCatalog;
import com.carddemo.batch.framework.Generation;
import com.carddemo.batch.framework.RecordFormat;
import com.carddemo.batch.framework.ReturnCode;
import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.traceability.CobolSource;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.util.List;
import java.util.Locale;
import org.springframework.batch.core.BatchStatus;
import org.springframework.batch.core.ExitStatus;
import org.springframework.batch.core.job.parameters.JobParameters;
import org.springframework.batch.core.listener.StepExecutionListener;
import org.springframework.batch.core.step.StepExecution;

/** DD access for the TRANREPT steps: KSDS unloads, sequential FB datasets and the report written fresh or to (+1). */
@CobolSource(program = "TRANREPT", note = "DD statements of STEP05R and STEP10R")
public final class TranReptDatasets {

    public static final String CODEPAGE = "CODEPAGE";

    private final DatasetResolver resolver;
    private final GdgCatalog catalog;

    public TranReptDatasets(DatasetResolver resolver, GdgCatalog catalog) {
        this.resolver = resolver;
        this.catalog = catalog;
    }

    public static CodePage codePage(JobParameters parameters) {
        return codePage(parameters.getString(CODEPAGE, "ASCII"));
    }

    public static CodePage codePage(String name) {
        return CodePage.valueOf(name.toUpperCase(Locale.ROOT));
    }

    /** A VSAM KSDS read through its unload: line sequential in ASCII (as GnuCOBOL unloads it), FB in EBCDIC. */
    public static RecordFormat ksdsFormat(CodePage codePage) {
        return codePage == CodePage.ASCII ? RecordFormat.LS : RecordFormat.FB;
    }

    public List<byte[]> read(StepExecution step, String dd, String defaultReference, RecordFormat format, int lrecl) {
        try {
            return format.read(Files.readAllBytes(resolver.resolve(step, dd, defaultReference)), lrecl);
        } catch (IOException e) {
            throw new UncheckedIOException("DD " + dd, e);
        }
    }

    /** {@code DISP=(NEW,CATLG,DELETE)}: a bound path is replaced atomically, a {@code base(+1)} default is cataloged. */
    public void write(StepExecution step, String dd, String defaultReference, List<byte[]> records, int lrecl) {
        java.io.ByteArrayOutputStream out = new java.io.ByteArrayOutputStream();
        records.forEach(record -> out.writeBytes(RecordFormat.FB.encode(record, lrecl)));
        byte[] bytes = out.toByteArray();
        String reference = step.getJobParameters().getString(BatchCommandLine.DD_PREFIX + dd, defaultReference);
        if (GdgCatalog.isRelativeReference(reference)) {
            String base = reference.substring(0, reference.length() - 4);
            Generation generation = catalog.allocate(base, step.getJobExecution().getJobInstanceId(),
                    step.getStepName(), dd);
            replace(generation.path(), bytes);
            catalog.catalog(generation);
        } else {
            replace(Path.of(reference), bytes);
        }
    }

    /** {@code IEFBR14} with {@code DISP=(MOD,DELETE)}: the previous output is gone before the steps that rebuild it. */
    public void delete(StepExecution step, String dd, String defaultReference) {
        Path path = resolver.resolve(step, dd, defaultReference);
        try {
            Files.deleteIfExists(path);
        } catch (IOException e) {
            throw new UncheckedIOException("delete " + path, e);
        }
    }

    /** REPROC ({@code IDCAMS REPRO}) run as a chunk step: an empty input ends RC 4, like {@code Idcams.repro}. */
    public static StepExecutionListener reproReturnCode() {
        return new StepExecutionListener() {
            @Override
            public ExitStatus afterStep(StepExecution step) {
                if (step.getStatus() == BatchStatus.COMPLETED) {
                    ReturnCode.set(step, step.getReadCount() == 0 ? ReturnCode.WARNING : ReturnCode.NORMAL);
                }
                return null;
            }
        };
    }

    static void replace(Path path, byte[] bytes) {
        try {
            Path dir = path.toAbsolutePath().getParent();
            Files.createDirectories(dir);
            Path temp = Files.createTempFile(dir, path.getFileName().toString(), ".tmp");
            Files.write(temp, bytes);
            Files.move(temp, path, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE);
        } catch (IOException e) {
            throw new UncheckedIOException("write " + path, e);
        }
    }
}
