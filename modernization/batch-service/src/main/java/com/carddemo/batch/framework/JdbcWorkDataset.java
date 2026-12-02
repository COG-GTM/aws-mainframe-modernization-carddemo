package com.carddemo.batch.framework;

import com.carddemo.common.traceability.NoCobolSource;
import java.util.ArrayList;
import java.util.List;
import org.springframework.jdbc.core.JdbcTemplate;

/** A batch-owned work dataset (e.g. TRXFL, EXPORT.DATA) as rows of {@code batch.work_dataset_record}. */
@NoCobolSource(reason = "SQL storage for batch-owned work datasets")
public final class JdbcWorkDataset implements ClusterStore {

    private final JdbcTemplate jdbc;
    private final String name;

    public JdbcWorkDataset(JdbcTemplate jdbc, String name) {
        this.jdbc = jdbc;
        this.name = name;
    }

    @Override
    public String name() {
        return name;
    }

    @Override
    public void truncate() {
        jdbc.update("delete from batch.work_dataset_record where dataset = ?", name);
    }

    @Override
    public long load(List<byte[]> records) {
        int start = jdbc.queryForObject("select coalesce(max(record_seq), 0) from batch.work_dataset_record "
                + "where dataset = ?", Integer.class, name);
        List<Object[]> rows = new ArrayList<>(records.size());
        for (int i = 0; i < records.size(); i++) {
            rows.add(new Object[] {name, start + i + 1, records.get(i)});
        }
        jdbc.batchUpdate("insert into batch.work_dataset_record (dataset, record_seq, record) values (?, ?, ?)", rows);
        return records.size();
    }

    @Override
    public List<byte[]> unload() {
        return jdbc.query("select record from batch.work_dataset_record where dataset = ? order by record_seq",
                (rs, n) -> rs.getBytes(1), name);
    }
}
