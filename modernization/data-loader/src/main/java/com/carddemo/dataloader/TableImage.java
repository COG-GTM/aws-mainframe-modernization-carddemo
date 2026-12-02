package com.carddemo.dataloader;

import com.carddemo.common.cobol.record.DecodedRecord;
import com.carddemo.common.cobol.record.FieldLayout;
import com.carddemo.common.cobol.record.RecordCodec;
import com.carddemo.common.traceability.CobolSource;
import com.carddemo.dataloader.Dataset.Table;
import java.math.BigDecimal;
import java.time.LocalDate;
import java.util.Arrays;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.stream.Collectors;

/**
 * A table row as its copybook record: the column values through RecordCodec (rules K, T, N, M, D, S in reverse), then
 * the {@link SourceForms} a column cannot hold. The loader observes the forms with it and the unloader writes with it,
 * so both sides agree on which bytes need a form. Reviewed exceptions ({@link ReviewedException}) are left unset.
 */
@CobolSource(program = "TRANBKP", note = "STEP05R REPROC: REPRO of a KSDS to a sequential file, record by record")
final class TableImage {

    private final Table table;
    private final RecordCodec codec;
    private final Map<String, Integer> columnOfField = new HashMap<>();
    private final Set<String> excepted;

    TableImage(Dataset dataset, RecordCodec codec) {
        this.table = dataset.table();
        this.codec = codec;
        for (int c = 0; c < table.columns().size(); c++) {
            columnOfField.put(table.columns().get(c).field(), c);
        }
        this.excepted = ReviewedException.of(dataset.name()).stream().map(ReviewedException::field)
                .collect(Collectors.toSet());
        Set<String> keys = codec.layout().fields().stream().map(FieldLayout::key).collect(Collectors.toSet());
        for (String field : excepted) {
            if (!keys.contains(field)) {
                // a renamed field would otherwise be kept as a FILLER-like source form (e.g. a CVV)
                throw new LoadException(dataset.name() + ": reviewed exception " + field
                        + " is not in the copybook layout");
            }
        }
    }

    /** The record bytes of {@code row} (the loader's column order), with the record's source forms applied. */
    byte[] encode(Object[] row, String recordKey, SourceForms forms) {
        byte[] out = encodeColumns(row);
        for (FieldLayout field : codec.layout().fields()) {
            if (excepted.contains(field.key())) {
                continue;
            }
            String form = forms.form(recordKey, field.key());
            if (form.equals(SourceForms.ENCODED)) {
                continue;
            }
            byte[] bytes = SourceForms.bytes(form, field.length(), codec.codePage());
            if (applies(field, row, form) || sameValue(field, row, recordKey, out, bytes)) {
                System.arraycopy(bytes, 0, out, field.offset(), field.length());
            }
        }
        return out;
    }

    /**
     * The forms {@code source} needs on top of the columns of {@code row}: {@link SourceForms#ENCODED} or the source's
     * form for every field. A form that neither applies nor decodes to the stored value would be lost: it fails the load.
     */
    Map<String, String> observe(Object[] row, String recordKey, byte[] source) {
        byte[] encoded = encodeColumns(row);
        Map<String, String> forms = new LinkedHashMap<>();
        for (FieldLayout field : codec.layout().fields()) {
            if (excepted.contains(field.key())) {
                continue;
            }
            if (Arrays.equals(encoded, field.offset(), field.offset() + field.length(),
                    source, field.offset(), field.offset() + field.length())) {
                forms.put(field.key(), SourceForms.ENCODED);
                continue;
            }
            String form = SourceForms.classify(source, field.offset(), field.length(), codec.codePage());
            byte[] bytes = SourceForms.bytes(form, field.length(), codec.codePage());
            if (!applies(field, row, form) && !sameValue(field, row, recordKey, encoded, bytes)) {
                throw new LoadException("key " + recordKey + " field " + field.key()
                        + ": the stored value cannot be unloaded to the same bytes (g-roundtrip)");
            }
            forms.put(field.key(), form);
        }
        return forms;
    }

    /** L32 placeholder record: LOW-VALUES in every field but FILLER, FILLER from its source form. */
    byte[] placeholder(String recordKey, SourceForms forms) {
        byte[] out = encodeColumns(new Object[table.columns().size()]);
        for (FieldLayout field : codec.layout().fields()) {
            String form = field.isFiller() ? forms.form(recordKey, field.key()) : SourceForms.LOW_VALUES;
            if (!form.equals(SourceForms.ENCODED)) {
                System.arraycopy(SourceForms.bytes(form, field.length(), codec.codePage()), 0, out,
                        field.offset(), field.length());
            }
        }
        return out;
    }

    /** FILLER forms of a placeholder record. */
    Map<String, String> observePlaceholder(byte[] source) {
        byte[] spaces = encodeColumns(new Object[table.columns().size()]);
        Map<String, String> forms = new LinkedHashMap<>();
        for (FieldLayout field : codec.layout().fields()) {
            if (field.isFiller()) {
                boolean same = Arrays.equals(spaces, field.offset(), field.offset() + field.length(),
                        source, field.offset(), field.offset() + field.length());
                forms.put(field.key(), same ? SourceForms.ENCODED
                        : SourceForms.classify(source, field.offset(), field.length(), codec.codePage()));
            }
        }
        return forms;
    }

    private byte[] encodeColumns(Object[] row) {
        DecodedRecord values = DecodedRecord.empty(codec.layout());
        for (int c = 0; c < table.columns().size(); c++) {
            Column column = table.columns().get(c);
            Object value = row[c];
            values.set(column.field(), switch (column.rule()) {
                case TEXT, TIMESTAMP -> value;
                case NUMBER -> value == null ? null : BigDecimal.valueOf(((Number) value).longValue());
                case MONEY -> value;
                case DATE -> value == null ? null : ((LocalDate) value).toString();
                case PASSWORD -> null;
            });
        }
        return codec.encode(values);
    }

    /** Key fields' bytes in key column order: the KSDS order of the records in the file's code page. */
    byte[] keyBytes(byte[] record) {
        java.io.ByteArrayOutputStream key = new java.io.ByteArrayOutputStream();
        for (Column column : table.keyColumns()) {
            FieldLayout field = codec.layout().fields().stream().filter(f -> f.key().equals(column.field()))
                    .findFirst().orElseThrow();
            key.write(record, field.offset(), field.length());
        }
        return key.toByteArray();
    }

    /**
     * Whether {@code bytes} in {@code field} load as the row's value: e.g. a positive amount without an overpunch, or a
     * text with a trailing tab. Such a form is kept only while the stored value is unchanged.
     */
    private boolean sameValue(FieldLayout field, Object[] row, String recordKey, byte[] record, byte[] bytes) {
        Integer c = columnOfField.get(field.key());
        if (c == null || table.columns().get(c).rule() == Column.Rule.PASSWORD) {
            return false;
        }
        byte[] candidate = record.clone();
        System.arraycopy(bytes, 0, candidate, field.offset(), field.length());
        try {
            Object loaded = DataLoader.value(table.columns().get(c), codec.decode(candidate), recordKey);
            Object stored = row[c];
            return loaded instanceof BigDecimal l && stored instanceof BigDecimal v ? l.compareTo(v) == 0
                    : Objects.equals(loaded, stored);
        } catch (RuntimeException e) {
            return false;
        }
    }

    /**
     * A form applies to a field with no column, or to a NULL or zero column whose source was uniform (blank,
     * LOW-VALUES, zeros): bytes the stored value cannot tell apart. Other forms apply only via {@link #sameValue}.
     */
    private boolean applies(FieldLayout field, Object[] row, String form) {
        Integer c = columnOfField.get(field.key());
        if (c == null) {
            return true;
        }
        Object value = row[c];
        boolean uniform = Set.of(SourceForms.SPACES, SourceForms.LOW_VALUES, SourceForms.ZEROS).contains(form);
        return switch (table.columns().get(c).rule()) {
            case TEXT, DATE, TIMESTAMP -> uniform && value == null;
            case NUMBER -> uniform && (value == null || ((Number) value).longValue() == 0);
            case MONEY -> uniform && (value == null || ((BigDecimal) value).signum() == 0);
            case PASSWORD -> false;
        };
    }
}
