package com.carddemo.common.cobol.record;

import com.carddemo.common.testsupport.CarddemoPaths;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

/** Loads copybooks from app/cpy for tests. */
final class Copybooks {

    private Copybooks() {
    }

    static String source(String copybook) {
        Path dir = CarddemoPaths.find("app/cpy");
        Path path = Files.exists(dir.resolve(copybook + ".cpy")) ? dir.resolve(copybook + ".cpy") : dir.resolve(copybook + ".CPY");
        try {
            return Files.readString(path, StandardCharsets.ISO_8859_1);
        } catch (IOException e) {
            throw new UncheckedIOException(e);
        }
    }

    static RecordLayout record(String copybook, String record) {
        return CopybookParser.parse(source(copybook), record);
    }
}
