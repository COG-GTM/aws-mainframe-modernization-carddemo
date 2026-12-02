package com.carddemo.dataloader;

import com.carddemo.common.traceability.NoCobolSource;
import java.util.List;
import java.util.Map;

/**
 * One sample dataset of {@code app/data}: its files, record layout, the JCL that loads it on the mainframe and where it
 * lands in PostgreSQL.
 *
 * @param name       dataset name used in messages and the report
 * @param ebcdicFile file under {@code app/data/EBCDIC} (RECFM=F), or null
 * @param asciiFile  file under {@code app/data/ASCII} (line sequential), or null
 * @param copybook   copybook under {@code app/cpy}
 * @param record     01-level record in the copybook
 * @param job        JCL member that loads the dataset (IDCAMS REPRO) or reads it
 * @param kind       how the dataset is loaded
 * @param table      target table ({@link Kind#TABLE}), or the table the dataset is checked against ({@link Kind#ALIAS})
 * @param work       work dataset spec ({@link Kind#WORK})
 */
@NoCobolSource(reason = "sample dataset catalog entry")
public record Dataset(String name, String ebcdicFile, String asciiFile, String copybook, String record, String job,
                      Kind kind, Table table, Work work) {

    /** How a dataset is loaded. */
    @NoCobolSource(reason = "loader dataset kinds")
    public enum Kind {
        /** VSAM KSDS loaded row per record into a service table. */
        TABLE,
        /** A byte-identical copy of another TABLE dataset: decoded and reconciled against that table, not loaded twice. */
        ALIAS,
        /** Sequential dataset kept as raw records in {@code batch.work_dataset_record}. */
        WORK,
        /** POSTTRAN input staged in {@code batch.dalytran_input} (s3.1 V5) under its own Spring Batch job instance. */
        STAGING,
        /** Placeholder file that holds no records (all LOW-VALUES), e.g. the TRANFILE seed {@code DALYTRAN.PS.INIT}. */
        NOT_DATA
    }

    /**
     * A target table.
     *
     * @param schema    owning service schema
     * @param name      table name
     * @param columns   mapped columns, key columns first
     * @param constants extra columns with a fixed value
     */
    @NoCobolSource(reason = "target table mapping")
    public record Table(String schema, String name, List<Column> columns, Map<String, Object> constants) {

        public String qualified() {
            return schema + "." + name;
        }

        public List<Column> keyColumns() {
            return columns.stream().filter(Column::key).toList();
        }

        public List<Column> moneyColumns() {
            return columns.stream().filter(c -> c.rule() == Column.Rule.MONEY).toList();
        }
    }

    /**
     * A sequential dataset stored as raw records.
     *
     * @param dataset   value of {@code batch.work_dataset_record.dataset}
     * @param keyFields fields that identify a record (with its record number) in the key-set check
     * @param totals    control totals: total name to money field (summed over records whose view holds the field)
     * @param views     REDEFINES selector field and its values, or empty
     */
    @NoCobolSource(reason = "work dataset mapping")
    /** {@code discarded}: record type to a field zeroed before the record is stored (rule V). */
    public record Work(String dataset, List<String> keyFields, Map<String, String> totals,
                       Map<String, String> views, Map<String, String> discarded) {
    }

    public String file(SourceFormat format) {
        return format == SourceFormat.EBCDIC ? ebcdicFile : asciiFile;
    }
}
