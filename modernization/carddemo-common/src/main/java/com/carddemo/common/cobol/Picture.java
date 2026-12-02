package com.carddemo.common.cobol;

import com.carddemo.common.traceability.NoCobolSource;
import java.util.Locale;

/**
 * A parsed {@code PICTURE} clause. {@code S9(10)V99} is numeric with 12 digits, scale 2, signed; {@code X(10)} is
 * alphanumeric; edited pictures such as {@code -ZZZ,ZZZ,ZZZ.ZZ} are kept as text of their printed width.
 */
@NoCobolSource(reason = "PICTURE clause semantics of the COBOL compiler, shared by every copybook")
public record Picture(Category category, int displayLength, int digits, int scale, boolean signed, String source) {

    /** PICTURE categories the codec distinguishes. */
    @NoCobolSource(reason = "PICTURE category")
    public enum Category { ALPHANUMERIC, NUMERIC, NUMERIC_EDITED }

    public static Picture parse(String picture) {
        String upper = picture.trim().toUpperCase(Locale.ROOT);
        StringBuilder expanded = new StringBuilder();
        for (int i = 0; i < upper.length(); i++) {
            char c = upper.charAt(i);
            if (c == '(') {
                int close = upper.indexOf(')', i);
                if (close < 0 || expanded.isEmpty()) {
                    throw new IllegalArgumentException("bad repeat in PIC " + picture);
                }
                int count = Integer.parseInt(upper.substring(i + 1, close).trim());
                if (count < 1) {
                    throw new IllegalArgumentException("bad repeat in PIC " + picture);
                }
                expanded.append(String.valueOf(expanded.charAt(expanded.length() - 1)).repeat(count - 1));
                i = close;
            } else {
                expanded.append(c);
            }
        }
        String s = expanded.toString();
        if (s.isEmpty()) {
            throw new IllegalArgumentException("empty PIC");
        }
        if (s.matches("S?9*(V9*)?") && s.indexOf('9') >= 0) {
            boolean signed = s.startsWith("S");
            int digits = (int) s.chars().filter(c -> c == '9').count();
            int v = s.indexOf('V');
            int scale = v < 0 ? 0 : (int) s.substring(v).chars().filter(c -> c == '9').count();
            if (digits > 31) {
                throw new IllegalArgumentException("more than 31 digits in PIC " + picture);
            }
            return new Picture(Category.NUMERIC, digits, digits, scale, signed, picture.trim());
        }
        if (s.matches("[XA9]+")) {
            return new Picture(Category.ALPHANUMERIC, s.length(), 0, 0, false, picture.trim());
        }
        if (s.indexOf('P') >= 0 || s.indexOf('S') >= 0 || s.indexOf('X') >= 0) {
            throw new IllegalArgumentException("unsupported PIC " + picture);
        }
        int length = s.length() - (int) s.chars().filter(c -> c == 'V').count();
        return new Picture(Category.NUMERIC_EDITED, length, 0, 0, false, picture.trim());
    }

    public boolean isNumeric() {
        return category == Category.NUMERIC;
    }

    public int integerDigits() {
        return digits - scale;
    }
}
