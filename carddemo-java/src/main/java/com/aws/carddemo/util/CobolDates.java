package com.aws.carddemo.util;

import java.time.Clock;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.format.DateTimeFormatter;
import java.time.format.DateTimeParseException;
import java.time.format.ResolverStyle;

/**
 * Java replacement for the date helpers used by CardDemo: CSUTLDTC (CEEDAYS date validation),
 * the COBDATFT assembler routine and FUNCTION CURRENT-DATE timestamp formatting.
 */
public final class CobolDates {

    /** YYYY-MM-DD with strict calendar validation. */
    public static final DateTimeFormatter ISO_DATE = DateTimeFormatter.ofPattern("uuuu-MM-dd")
            .withResolverStyle(ResolverStyle.STRICT);
    /** DB2-style timestamp written by batch programs (Z-GET-DB2-FORMAT-TIMESTAMP). */
    public static final DateTimeFormatter DB2_TIMESTAMP = DateTimeFormatter.ofPattern("yyyy-MM-dd-HH.mm.ss.SS'0000'");
    /** Timestamp written by online programs (GET-CURRENT-TIMESTAMP). */
    public static final DateTimeFormatter ONLINE_TIMESTAMP = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss.SS'0000'");

    private CobolDates() {
    }

    public static boolean isValidDate(String yyyyMmDd) {
        return parse(yyyyMmDd) != null;
    }

    public static LocalDate parse(String yyyyMmDd) {
        if (yyyyMmDd == null || yyyyMmDd.length() != 10) {
            return null;
        }
        try {
            return LocalDate.parse(yyyyMmDd, ISO_DATE);
        } catch (DateTimeParseException e) {
            return null;
        }
    }

    public static String db2Timestamp(Clock clock) {
        return LocalDateTime.now(clock).format(DB2_TIMESTAMP);
    }

    public static String onlineTimestamp(Clock clock) {
        return LocalDateTime.now(clock).format(ONLINE_TIMESTAMP);
    }
}
