package com.carddemo.batch.framework;

import com.carddemo.common.traceability.NoCobolSource;
import java.nio.file.Files;
import java.util.List;
import org.springframework.batch.core.scope.context.StepSynchronizationManager;
import org.springframework.batch.infrastructure.item.support.AbstractItemCountingItemStreamItemReader;

/**
 * Sequential input DD read as raw records (decode them with {@code RecordCodec}). The read count is checkpointed
 * with each chunk, so a restart resumes after the last committed record. It holds per-execution state, so declare it
 * as a {@code @StepScope} bean.
 */
@NoCobolSource(reason = "Sequential file READ of an input DD; the program logic lives in the processor")
public class DatasetReader extends AbstractItemCountingItemStreamItemReader<byte[]> {

    private final String ddName;
    private final String defaultReference;
    private final RecordFormat format;
    private final int lrecl;
    private final DatasetResolver resolver;
    private List<byte[]> records;
    private int next;

    public DatasetReader(String ddName, String defaultReference, RecordFormat format, int lrecl,
                         DatasetResolver resolver) {
        this.ddName = ddName;
        this.defaultReference = defaultReference;
        this.format = format;
        this.lrecl = lrecl;
        this.resolver = resolver;
        setName("DD." + ddName);
    }

    @Override
    protected void doOpen() throws Exception {
        var step = StepSynchronizationManager.getContext().getStepExecution();
        records = format.read(Files.readAllBytes(resolver.resolve(step, ddName, defaultReference)), lrecl);
        next = 0;
    }

    @Override
    protected byte[] doRead() {
        return next < records.size() ? records.get(next++) : null;
    }

    @Override
    protected void jumpToItem(int itemIndex) {
        next = Math.min(itemIndex, records.size());
    }

    @Override
    protected void doClose() {
        records = null;
    }
}
