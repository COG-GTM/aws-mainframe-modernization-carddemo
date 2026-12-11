package com.carddemo.legacyio;

import com.carddemo.legacyio.copybook.Usage;

/** How records follow each other in a file. */
public enum RecordFormat {
    /** Fixed-length records back to back with no separators: RECFM=FB datasets ({@code app/data/EBCDIC}). */
    FIXED,
    /** One record per line ({@code ORGANIZATION LINE SEQUENTIAL}, {@code app/data/ASCII}). */
    LINE_SEQUENTIAL;

    /** The format the CardDemo sample files use for an encoding. */
    public static RecordFormat defaultFor(Encoding encoding) {
        return encoding == Encoding.EBCDIC ? FIXED : LINE_SEQUENTIAL;
    }

    /**
     * The format for records of a layout: {@link #FIXED} when it has binary or packed fields, whose bytes can contain
     * line endings (e.g. the EXPORT file in either encoding), otherwise {@link #defaultFor(Encoding)}.
     */
    public static RecordFormat defaultFor(RecordLayout layout, Encoding encoding) {
        boolean storedNumbers = layout.fields().stream().anyMatch(f -> f.isNumeric() && f.usage() != Usage.DISPLAY);
        return storedNumbers ? FIXED : defaultFor(encoding);
    }
}
