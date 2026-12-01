package com.aws.carddemo.seed;

/** Physical format of a sequential (VSAM unload) data set. */
public enum RecordFormat {
    /** Line-delimited fixed-width text (app/data/ASCII). */
    ASCII,
    /** Fixed-length EBCDIC (IBM-037) records without delimiters (app/data/EBCDIC). */
    EBCDIC
}
