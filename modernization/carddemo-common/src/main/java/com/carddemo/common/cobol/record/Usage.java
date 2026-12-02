package com.carddemo.common.cobol.record;

import com.carddemo.common.cobol.BinaryNumber;
import com.carddemo.common.cobol.PackedDecimal;
import com.carddemo.common.cobol.Picture;
import com.carddemo.common.traceability.NoCobolSource;

/** {@code USAGE} of an elementary item and the storage it takes for a picture. */
@NoCobolSource(reason = "USAGE clause semantics of the COBOL compiler")
public enum Usage {
    DISPLAY, BINARY, PACKED;

    public int storageLength(Picture picture) {
        return switch (this) {
            case DISPLAY -> picture.displayLength();
            case BINARY -> BinaryNumber.length(numeric(picture).digits());
            case PACKED -> PackedDecimal.length(numeric(picture).digits());
        };
    }

    private Picture numeric(Picture picture) {
        if (!picture.isNumeric()) {
            throw new IllegalArgumentException(this + " needs a numeric PIC, not " + picture.source());
        }
        return picture;
    }
}
