package com.carddemo.batch.framework;

import com.carddemo.common.traceability.CobolSource;
import java.io.IOException;
import java.nio.ByteBuffer;
import java.nio.channels.FileChannel;
import java.nio.file.Files;
import java.nio.file.StandardOpenOption;
import org.springframework.batch.core.BatchStatus;
import org.springframework.batch.core.ExitStatus;
import org.springframework.batch.core.listener.StepExecutionListener;
import org.springframework.batch.core.step.StepExecution;
import org.springframework.batch.infrastructure.item.Chunk;
import org.springframework.batch.infrastructure.item.ExecutionContext;
import org.springframework.batch.infrastructure.item.ItemStream;
import org.springframework.batch.infrastructure.item.ItemStreamException;

/**
 * Output DD {@code base(+1)} of a chunk step: records go to the job instance's pending generation; the committed
 * length is checkpointed with each chunk, and a restart truncates the file to it before resuming, so no record is
 * written twice (L23). The generation is cataloged when the step completes. Register it on the step as writer
 * ({@code .writer(output::write)}), stream and listener. It holds per-execution state, so declare it as a
 * {@code @StepScope} bean: concurrent executions of a job then each get their own instance.
 */
@CobolSource(program = "DEFGDGB", note = "DSN=base(+1),DISP=(NEW,CATLG,DELETE): cataloged on normal end")
public class GenerationOutput implements ItemStream, StepExecutionListener {

    private final GdgCatalog catalog;
    private final String base;
    private final String ddName;
    private final String offsetKey;
    private Generation generation;
    private FileChannel channel;

    public GenerationOutput(GdgCatalog catalog, String base, String ddName) {
        this.catalog = catalog;
        this.base = base;
        this.ddName = ddName;
        this.offsetKey = "DD." + ddName + ".committed-bytes";
    }

    @Override
    public void beforeStep(StepExecution step) {
        generation = catalog.allocate(base, step.getJobExecution().getJobInstanceId(), step.getStepName(), ddName);
    }

    @Override
    public void open(ExecutionContext context) {
        try {
            Files.createDirectories(generation.path().getParent());
            channel = FileChannel.open(generation.path(), StandardOpenOption.CREATE, StandardOpenOption.WRITE);
            long committed = context.getLong(offsetKey, 0L);
            if (channel.size() < committed) {
                throw new ItemStreamException(generation.dsn() + " has " + channel.size() + " bytes but "
                        + committed + " were committed; it cannot be resumed");
            }
            channel.truncate(committed);
            channel.position(committed);
        } catch (IOException e) {
            throw new ItemStreamException("cannot open " + generation.dsn() + " for DD " + ddName, e);
        }
    }

    public void write(Chunk<? extends byte[]> chunk) throws IOException {
        for (byte[] record : chunk) {
            ByteBuffer buffer = ByteBuffer.wrap(generation.format().encode(record, generation.lrecl()));
            while (buffer.hasRemaining()) {
                channel.write(buffer);
            }
        }
    }

    @Override
    public void update(ExecutionContext context) {
        try {
            channel.force(false);
            context.putLong(offsetKey, channel.position());
        } catch (IOException e) {
            throw new ItemStreamException("cannot checkpoint " + generation.dsn(), e);
        }
    }

    @Override
    public void close() {
        try {
            if (channel != null) {
                channel.close();
            }
        } catch (IOException e) {
            throw new ItemStreamException("cannot close " + generation.dsn(), e);
        } finally {
            channel = null;
        }
    }

    @Override
    public ExitStatus afterStep(StepExecution step) {
        if (step.getStatus() != BatchStatus.COMPLETED) {
            return null;
        }
        try {
            generation = catalog.catalog(generation);
            return null;
        } catch (RuntimeException e) {
            // Spring Batch only logs afterStep exceptions; fail the step so the job cannot go on without the catalog
            // entry. Its restart reads nothing more, keeps the file and catalogs it again.
            step.setStatus(BatchStatus.FAILED);
            step.addFailureException(e);
            return ExitStatus.FAILED.addExitDescription(e);
        }
    }

    public Generation generation() {
        return generation;
    }
}
