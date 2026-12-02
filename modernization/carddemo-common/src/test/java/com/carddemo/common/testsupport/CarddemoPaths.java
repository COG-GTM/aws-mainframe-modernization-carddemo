package com.carddemo.common.testsupport;

import java.nio.file.Files;
import java.nio.file.Path;

/** Locates repository files from any module's working directory. */
public final class CarddemoPaths {

    private CarddemoPaths() {
    }

    /** Walks up from the working directory to the first ancestor containing {@code relative}. */
    public static Path find(String relative) {
        Path dir = Path.of(System.getProperty("user.dir")).toAbsolutePath();
        for (Path d = dir; d != null; d = d.getParent()) {
            Path candidate = d.resolve(relative);
            if (Files.exists(candidate)) {
                return candidate;
            }
        }
        throw new IllegalStateException(relative + " not found above " + dir);
    }
}
