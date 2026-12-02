package com.carddemo.common.cobol.date;

import com.carddemo.common.cobol.CobolText;
import com.carddemo.common.traceability.CobolSource;
import com.carddemo.common.traceability.NoCobolSource;
import java.time.LocalDate;
import java.time.temporal.ChronoUnit;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;

/**
 * Port of CSUTLDTC: validates a date against a picture string the way LE {@code CEEDAYS} does and builds the
 * 80-byte result message ({@code LS-RESULT}). The CEEDAYS checks are a reconstruction from IBM's documented
 * feedback codes (lessons L34, V2): picture tokens {@code YYYY}, {@code MM}, {@code DD}, {@code DDD} plus literal
 * separators; trailing blanks of date and picture are ignored; checks run picture (2518), length (2507), digits and
 * separators (2520), month (2517), day of month / year (2508), then the Lilian range 1582-10-15..9999-12-31 (2513).
 * One shared implementation for the COTRN02C, CORPT00C and CSUTLDPY ports (architecture.md maps CSUTLDTC here).
 */
@CobolSource(program = "CSUTLDTC", paragraph = "A000-MAIN", note = "CALL CEEDAYS, EVALUATE feedback token")
public final class Csutldtc {

    /** CEEDAYS feedback conditions and the 15-character WS-RESULT text CSUTLDTC moves for each. */
    @CobolSource(program = "CSUTLDTC", paragraph = "A000-MAIN", note = "88-levels of FEEDBACK-TOKEN-VALUE")
    public enum Feedback {
        VALID(0, 0, "Date is valid"),
        INSUFFICIENT_DATA(3, 2507, "Insufficient"),
        BAD_DATE_VALUE(3, 2508, "Datevalue error"),
        INVALID_ERA(3, 2509, "Invalid Era"),
        UNSUPPORTED_RANGE(3, 2513, "Unsupp. Range"),
        INVALID_MONTH(3, 2517, "Invalid month"),
        BAD_PIC_STRING(3, 2518, "Bad Pic String"),
        NON_NUMERIC_DATA(3, 2520, "Nonnumeric data"),
        YEAR_IN_ERA_ZERO(3, 2521, "YearInEra is 0");

        private final int severity;
        private final int messageNumber;
        private final String text;

        Feedback(int severity, int messageNumber, String text) {
            this.severity = severity;
            this.messageNumber = messageNumber;
            this.text = text;
        }

        public int severity() {
            return severity;
        }

        public int messageNumber() {
            return messageNumber;
        }

        public String text() {
            return text;
        }
    }

    /**
     * CSUTLDTC's outputs: {@code message} is LS-RESULT, {@code returnCode} is RETURN-CODE (the severity);
     * {@code lilianDay} is CEEDAYS' output (0 unless valid), which CSUTLDTC itself does not return.
     */
    @CobolSource(program = "CSUTLDTC", paragraph = "A000-MAIN", note = "WS-MESSAGE layout")
    public record Result(Feedback feedback, String message, int lilianDay) {

        public boolean isValid() {
            return feedback == Feedback.VALID;
        }

        public int returnCode() {
            return feedback.severity();
        }

        /** {@code CSUTLDTC-RESULT-SEV-CD}: first 4 bytes of LS-RESULT. */
        public String severityCode() {
            return message.substring(0, 4);
        }

        /** {@code CSUTLDTC-RESULT-MSG-NUM}: bytes 16-19 of LS-RESULT. */
        public String messageNumber() {
            return message.substring(15, 19);
        }

        /** COTRN02C and CORPT00C accept severity {@code 0000} or message {@code 2513}; CSUTLDPY accepts only severity 0. */
        @CobolSource(program = "COTRN02C", paragraph = "VALIDATE-INPUT-DATA-FIELDS")
        @CobolSource(program = "CORPT00C", paragraph = "PROCESS-ENTER-KEY")
        public boolean acceptedByOnlineEdit() {
            return "0000".equals(severityCode()) || "2513".equals(messageNumber());
        }
    }

    private static final LocalDate LILIAN_DAY_ZERO = LocalDate.of(1582, 10, 14);
    private static final LocalDate LILIAN_FIRST = LocalDate.of(1582, 10, 15);

    private Csutldtc() {
    }

    /** {@code CALL 'CSUTLDTC' USING LS-DATE X(10), LS-DATE-FORMAT X(10), LS-RESULT X(80)}. */
    @CobolSource(program = "CSUTLDTC", paragraph = "A000-MAIN")
    public static Result validate(String date, String format) {
        String lsDate = CobolText.fixedWidth(date, 10);
        String lsFormat = CobolText.fixedWidth(format, 10);
        int[] lilian = {0};
        Feedback feedback = ceedays(lsDate, lsFormat, lilian);
        return new Result(feedback, message(feedback, lsDate, lsFormat), lilian[0]);
    }

    /**
     * After CEEDAYS, A000-MAIN does {@code MOVE WS-DATE-TO-TEST TO WS-DATE}: the 12-byte group (binary
     * Vstring-length 10, i.e. bytes X'000A', then the date) truncated to X(10). The echo after {@code TstDate:} is
     * therefore those two bytes (as the characters NUL and LF, their ASCII/GnuCOBOL reading) plus the first 8 date bytes.
     */
    private static String message(Feedback feedback, String lsDate, String format) {
        String date = "\u0000\n" + lsDate.substring(0, 8);
        String text = String.format(Locale.ROOT, "%04d", feedback.severity())
                + CobolText.fixedWidth("Mesg Code:", 11)
                + String.format(Locale.ROOT, "%04d", feedback.messageNumber())
                + " " + CobolText.fixedWidth(feedback.text(), 15)
                + " " + CobolText.fixedWidth("TstDate:", 9) + date
                + " " + CobolText.fixedWidth("Mask used:", 10) + format
                + " " + "   ";
        return CobolText.fixedWidth(text, 80);
    }

    @NoCobolSource(reason = "Picture-string token")
    private record Token(String kind, int start, int length) {
    }

    private static Feedback ceedays(String rawDate, String rawFormat, int[] lilian) {
        String format = rtrim(rawFormat).toUpperCase(Locale.ROOT);
        String date = rtrim(rawDate);
        List<Token> tokens = tokens(format);
        if (tokens == null) {
            return Feedback.BAD_PIC_STRING;
        }
        if (date.length() < format.length()) {
            return Feedback.INSUFFICIENT_DATA;
        }
        if (date.length() > format.length()) {
            return Feedback.NON_NUMERIC_DATA;
        }
        int year = 0;
        int month = 0;
        int day = 0;
        int dayOfYear = 0;
        for (Token token : tokens) {
            String part = date.substring(token.start(), token.start() + token.length());
            if (token.kind().equals("SEP")) {
                if (!part.equals(format.substring(token.start(), token.start() + token.length()))) {
                    return Feedback.NON_NUMERIC_DATA;
                }
                continue;
            }
            if (!part.chars().allMatch(c -> c >= '0' && c <= '9')) {
                return Feedback.NON_NUMERIC_DATA;
            }
            int value = Integer.parseInt(part);
            switch (token.kind()) {
                case "YYYY" -> year = value;
                case "MM" -> month = value;
                case "DD" -> day = value;
                default -> dayOfYear = value;
            }
        }
        boolean julian = tokens.stream().anyMatch(t -> t.kind().equals("DDD"));
        LocalDate resolved;
        if (julian) {
            int daysInYear = LocalDate.of(Math.max(year, 1), 1, 1).isLeapYear() ? 366 : 365;
            if (dayOfYear < 1 || dayOfYear > daysInYear) {
                return Feedback.BAD_DATE_VALUE;
            }
            resolved = LocalDate.ofYearDay(Math.max(year, 1), dayOfYear);
        } else {
            if (month < 1 || month > 12) {
                return Feedback.INVALID_MONTH;
            }
            int leapYear = year == 0 ? 2000 : year;
            if (day < 1 || day > LocalDate.of(leapYear, month, 1).lengthOfMonth()) {
                return Feedback.BAD_DATE_VALUE;
            }
            if (year == 0) {
                return Feedback.UNSUPPORTED_RANGE;
            }
            resolved = LocalDate.of(year, month, day);
        }
        if (year == 0 || resolved.isBefore(LILIAN_FIRST)) {
            return Feedback.UNSUPPORTED_RANGE;
        }
        lilian[0] = (int) ChronoUnit.DAYS.between(LILIAN_DAY_ZERO, resolved);
        return Feedback.VALID;
    }

    /** Splits the picture into YYYY/MM/DD/DDD tokens and separators; null if it is not a usable date picture. */
    private static List<Token> tokens(String format) {
        List<Token> tokens = new ArrayList<>();
        int i = 0;
        while (i < format.length()) {
            char c = format.charAt(i);
            if (Character.isLetter(c)) {
                int j = i;
                while (j < format.length() && format.charAt(j) == c) {
                    j++;
                }
                String run = format.substring(i, j);
                if (!List.of("YYYY", "MM", "DD", "DDD").contains(run)) {
                    return null;
                }
                tokens.add(new Token(run, i, run.length()));
                i = j;
            } else if (c >= '0' && c <= '9') {
                return null;
            } else {
                tokens.add(new Token("SEP", i, 1));
                i++;
            }
        }
        List<String> kinds = tokens.stream().map(Token::kind).filter(k -> !k.equals("SEP")).toList();
        boolean gregorian = kinds.size() == 3 && kinds.containsAll(List.of("YYYY", "MM", "DD"));
        boolean julian = kinds.size() == 2 && kinds.containsAll(List.of("YYYY", "DDD"));
        return gregorian || julian ? tokens : null;
    }

    private static String rtrim(String text) {
        int end = text.length();
        while (end > 0 && (text.charAt(end - 1) == ' ' || text.charAt(end - 1) == '\0')) {
            end--;
        }
        return text.substring(0, end);
    }
}
