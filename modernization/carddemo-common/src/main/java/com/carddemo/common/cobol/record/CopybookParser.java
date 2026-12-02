package com.carddemo.common.cobol.record;

import com.carddemo.common.cobol.Picture;
import com.carddemo.common.traceability.NoCobolSource;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.List;
import java.util.Locale;
import java.util.Set;

/**
 * Reads the data description entries of a copybook (fixed format: sequence area, indicator column 7, area A/B up
 * to column 72; tab-indented lines are read to their end) into {@link RecordLayout}s, one per 01/77 level. Understands PIC, USAGE (DISPLAY, COMP, COMP-4,
 * BINARY, COMP-3, PACKED-DECIMAL), REDEFINES and OCCURS [DEPENDING ON]; VALUE and 88 levels are skipped. COMP-5
 * (native binary, not limited by the picture) is rejected; CardDemo does not use it.
 */
@NoCobolSource(reason = "Copybook reader (the compiler's DATA DIVISION parsing), no COBOL program counterpart")
public final class CopybookParser {

    private static final Set<String> CLAUSES = Set.of("PIC", "PICTURE", "USAGE", "COMP", "COMPUTATIONAL", "COMP-3",
            "COMPUTATIONAL-3", "COMP-4", "COMPUTATIONAL-4", "COMP-5", "COMPUTATIONAL-5", "BINARY", "PACKED-DECIMAL",
            "DISPLAY", "REDEFINES", "OCCURS", "VALUE", "VALUES", "JUST", "JUSTIFIED", "BLANK", "SYNC",
            "SYNCHRONIZED", "SIGN", "INDEXED", "ASCENDING", "DESCENDING", "EXTERNAL", "GLOBAL");

    private CopybookParser() {
    }

    /** Every 01/77-level record in {@code source}. */
    public static List<RecordLayout> parse(String source) {
        List<RecordLayout> records = new ArrayList<>();
        Deque<CopybookItem> stack = new ArrayDeque<>();
        CopybookItem root = null;
        for (String entry : entries(source)) {
            List<String> tokens = tokenize(entry);
            if (tokens.isEmpty() || !tokens.get(0).matches("\\d{1,2}")) {
                continue;
            }
            int level = Integer.parseInt(tokens.get(0));
            if (level == 88 || level == 66) {
                continue;
            }
            CopybookItem item = item(level, tokens);
            if (level == 1 || level == 77) {
                if (root != null) {
                    records.add(new RecordLayout(root));
                }
                root = item;
                stack.clear();
                stack.push(item);
                continue;
            }
            if (root == null) {
                throw new IllegalArgumentException("level " + level + " " + item.name() + " outside an 01 record");
            }
            while (stack.peek().level() >= level) {
                stack.pop();
                if (stack.isEmpty()) {
                    throw new IllegalArgumentException("bad level structure at " + item.name());
                }
            }
            stack.peek().add(item);
            stack.push(item);
        }
        if (root != null) {
            records.add(new RecordLayout(root));
        }
        return records;
    }

    public static RecordLayout parse(String source, String recordName) {
        return parse(source).stream().filter(r -> r.name().equals(recordName)).findFirst()
                .orElseThrow(() -> new IllegalArgumentException("record " + recordName + " not in copybook"));
    }

    private static CopybookItem item(int level, List<String> tokens) {
        int i = 1;
        String name = "FILLER";
        if (i < tokens.size() && !CLAUSES.contains(upper(tokens.get(i)))) {
            name = upper(tokens.get(i++));
        }
        Picture picture = null;
        Usage usage = Usage.DISPLAY;
        int occurs = 1;
        String redefines = null;
        while (i < tokens.size()) {
            String t = upper(tokens.get(i++));
            switch (t) {
                case "PIC", "PICTURE" -> {
                    if (upper(tokens.get(i)).equals("IS")) {
                        i++;
                    }
                    picture = Picture.parse(tokens.get(i++));
                }
                case "USAGE" -> {
                    if (upper(tokens.get(i)).equals("IS")) {
                        i++;
                    }
                }
                case "COMP", "COMPUTATIONAL", "COMP-4", "COMPUTATIONAL-4", "BINARY" -> usage = Usage.BINARY;
                case "COMP-3", "COMPUTATIONAL-3", "PACKED-DECIMAL" -> usage = Usage.PACKED;
                case "DISPLAY" -> usage = Usage.DISPLAY;
                case "REDEFINES" -> redefines = upper(tokens.get(i++));
                case "OCCURS" -> {
                    occurs = Integer.parseInt(tokens.get(i++));
                    if (i < tokens.size() && upper(tokens.get(i)).equals("TO")) {
                        occurs = Integer.parseInt(tokens.get(i + 1));
                        i += 2;
                    }
                }
                case "SIGN", "SYNC", "SYNCHRONIZED", "COMP-5", "COMPUTATIONAL-5" ->
                        throw new IllegalArgumentException(t + " clause not supported (" + name + ")");
                default -> {
                    // VALUE literals, TIMES, DEPENDING ON x, INDEXED BY x, JUSTIFIED, BLANK WHEN ZERO: no storage effect
                }
            }
        }
        return new CopybookItem(level, name, picture, usage, occurs, redefines);
    }

    /** Joins area A/B of every non-comment line and splits on separator periods outside literals. */
    static List<String> entries(String source) {
        StringBuilder text = new StringBuilder();
        for (String raw : source.split("\r?\n")) {
            String line = expandTabs(raw);
            if (line.length() <= 6) {
                continue;
            }
            char indicator = line.charAt(6);
            if (indicator == '*' || indicator == '/') {
                continue;
            }
            // Tab-indented lines (CUSTREC, read by CBSTM03A) run past column 72 once expanded; keep their tail.
            int end = raw.indexOf('\t') >= 0 ? line.length() : Math.min(72, line.length());
            text.append(line, 7, Math.max(7, end)).append(' ');
        }
        List<String> entries = new ArrayList<>();
        StringBuilder current = new StringBuilder();
        char quote = 0;
        for (int i = 0; i < text.length(); i++) {
            char c = text.charAt(i);
            if (quote != 0) {
                if (c == quote) {
                    quote = 0;
                }
            } else if (c == '\'' || c == '"') {
                quote = c;
            } else if (c == '.' && (i + 1 == text.length() || Character.isWhitespace(text.charAt(i + 1)))) {
                entries.add(current.toString().trim());
                current.setLength(0);
                continue;
            }
            current.append(c);
        }
        if (!current.toString().isBlank()) {
            entries.add(current.toString().trim());
        }
        return entries;
    }

    private static List<String> tokenize(String entry) {
        List<String> tokens = new ArrayList<>();
        StringBuilder current = new StringBuilder();
        char quote = 0;
        for (int i = 0; i < entry.length(); i++) {
            char c = entry.charAt(i);
            if (quote != 0) {
                current.append(c);
                if (c == quote) {
                    quote = 0;
                }
            } else if (c == '\'' || c == '"') {
                quote = c;
                current.append(c);
            } else if (Character.isWhitespace(c)) {
                if (!current.isEmpty()) {
                    tokens.add(current.toString());
                    current.setLength(0);
                }
            } else {
                current.append(c);
            }
        }
        if (!current.isEmpty()) {
            tokens.add(current.toString());
        }
        return tokens;
    }

    private static String expandTabs(String line) {
        if (line.indexOf('\t') < 0) {
            return line;
        }
        StringBuilder out = new StringBuilder();
        for (char c : line.toCharArray()) {
            if (c == '\t') {
                do {
                    out.append(' ');
                } while (out.length() % 8 != 0);
            } else {
                out.append(c);
            }
        }
        return out.toString();
    }

    private static String upper(String token) {
        return token.toUpperCase(Locale.ROOT);
    }
}
