package com.carddemo.common.cobol.record;

import com.carddemo.common.cobol.BinaryNumber;
import com.carddemo.common.cobol.CobolText;
import com.carddemo.common.cobol.CodePage;
import com.carddemo.common.cobol.PackedDecimal;
import com.carddemo.common.cobol.Picture;
import com.carddemo.common.cobol.ZonedDecimal;
import com.carddemo.common.traceability.CobolSource;
import java.math.BigDecimal;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Copybook-driven fixed-width record codec: PIC X, zoned decimal with overpunched sign, COMP-3, COMP, REDEFINES
 * (via a {@link ViewSelector}) and OCCURS, over EBCDIC cp037 or ASCII. Encoding starts from spaces, truncates extra
 * decimals and rejects high-order overflow (L1, L2); callers that need COBOL's silent truncation apply
 * {@link com.carddemo.common.cobol.CobolDecimal#move} first.
 */
@CobolSource(program = "CBEXPORT", paragraph = "5200-CREATE-TRAN-EXP-REC", note = "fills EXPORT-RECORD fields by copybook layout")
@CobolSource(program = "CBIMPORT", paragraph = "2100-READ-EXPORT-RECORD", note = "reads EXPORT-RECORD by copybook layout")
public final class RecordCodec {

    private final RecordLayout layout;
    private final CodePage codePage;
    private final ViewSelector selector;

    private RecordCodec(RecordLayout layout, CodePage codePage, ViewSelector selector) {
        this.layout = layout;
        this.codePage = codePage;
        this.selector = selector;
    }

    public static RecordCodec of(RecordLayout layout, CodePage codePage) {
        return new RecordCodec(layout, codePage, ViewSelector.none());
    }

    public RecordCodec withViews(ViewSelector viewSelector) {
        return new RecordCodec(layout, codePage, viewSelector);
    }

    public RecordLayout layout() {
        return layout;
    }

    public CodePage codePage() {
        return codePage;
    }

    public DecodedRecord decode(byte[] record) {
        return decode(record, DecodeMode.STRICT);
    }

    public DecodedRecord decode(byte[] record, DecodeMode mode) {
        if (record.length != layout.length()) {
            throw new IllegalArgumentException(layout.name() + " is " + layout.length() + " bytes, got " + record.length);
        }
        Set<String> view = selector.select(key -> decodeField(record, layout.field(key, Set.of()), DecodeMode.STRICT));
        Map<String, Object> values = new LinkedHashMap<>();
        for (FieldLayout field : layout.fields(view)) {
            values.put(field.key(), decodeField(record, field, mode));
        }
        return new DecodedRecord(layout.name(), view, values);
    }

    /** Encodes in the record's view; a discriminator that selects a different view is refused (L6). */
    public byte[] encode(DecodedRecord values) {
        Set<String> selected = selector.select(values::get);
        Set<String> view = values.view().isEmpty() ? selected : values.view();
        if (!values.view().isEmpty() && !selected.isEmpty() && !selected.equals(values.view())) {
            throw new IllegalArgumentException(layout.name() + " values are in view " + values.view()
                    + " but their discriminator selects " + selected);
        }
        byte[] out = new byte[layout.length()];
        Arrays.fill(out, codePage.space());
        List<FieldLayout> fields = layout.fields(view);
        for (FieldLayout field : fields) {
            Object value = values.get(field.key());
            try {
                encodeField(value, field, out);
            } catch (IllegalArgumentException | ArithmeticException | ClassCastException e) {
                throw new CobolDataException(layout.name(), field.key(), field.offset(), e.getMessage(), e);
            }
        }
        return out;
    }

    private Object decodeField(byte[] record, FieldLayout field, DecodeMode mode) {
        Picture picture = field.picture();
        try {
            if (!picture.isNumeric()) {
                return codePage.decode(record, field.offset(), field.length());
            }
            return switch (field.usage()) {
                case DISPLAY -> ZonedDecimal.decode(codePage.decode(record, field.offset(), field.length()),
                        picture.scale(), picture.signed());
                case PACKED -> PackedDecimal.decode(record, field.offset(), picture.digits(), picture.scale(), picture.signed());
                case BINARY -> BinaryNumber.decode(record, field.offset(), picture.digits(), picture.scale(), picture.signed());
            };
        } catch (IllegalArgumentException | ArithmeticException e) {
            if (mode == DecodeMode.LENIENT) {
                return new RawBytes(Arrays.copyOfRange(record, field.offset(), field.offset() + field.length()));
            }
            throw new CobolDataException(layout.name(), field.key(), field.offset(), e.getMessage(), e);
        }
    }

    private void encodeField(Object value, FieldLayout field, byte[] out) {
        if (value instanceof RawBytes raw) {
            if (raw.length() != field.length()) {
                throw new IllegalArgumentException("raw value is " + raw.length() + " bytes, field is " + field.length());
            }
            System.arraycopy(raw.bytes(), 0, out, field.offset(), field.length());
            return;
        }
        Picture picture = field.picture();
        if (!picture.isNumeric()) {
            byte[] text = codePage.encode(CobolText.fixedWidth((String) value, field.length()));
            System.arraycopy(text, 0, out, field.offset(), field.length());
            return;
        }
        BigDecimal number = value == null ? BigDecimal.ZERO : (BigDecimal) value;
        switch (field.usage()) {
            case DISPLAY -> {
                byte[] text = codePage.encode(ZonedDecimal.encode(number, picture.digits(), picture.scale(), picture.signed()));
                System.arraycopy(text, 0, out, field.offset(), field.length());
            }
            case PACKED -> PackedDecimal.encode(number, picture.digits(), picture.scale(), picture.signed(), out, field.offset());
            case BINARY -> BinaryNumber.encode(number, picture.digits(), picture.scale(), picture.signed(), out, field.offset());
        }
    }
}
