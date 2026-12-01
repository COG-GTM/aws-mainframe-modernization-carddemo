package com.aws.carddemo.util;

import java.io.BufferedWriter;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.FileSystems;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermissions;
import java.util.Set;

/** Batch outputs hold PAN/SSN/CVV data, so they are created owner-read/write only (rw-------) on POSIX. */
public final class PrivateFiles {

    private PrivateFiles() {
    }

    public static Path writeString(Path file, String content) throws IOException {
        try (BufferedWriter w = newWriter(file)) {
            w.write(content);
        }
        return file;
    }

    public static BufferedWriter newWriter(Path file) throws IOException {
        Path parent = file.toAbsolutePath().getParent();
        if (parent != null) {
            Files.createDirectories(parent);
        }
        if (FileSystems.getDefault().supportedFileAttributeViews().contains("posix")) {
            Files.deleteIfExists(file);
            Files.createFile(file, PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rw-------")));
            Files.setPosixFilePermissions(file, Set.copyOf(PosixFilePermissions.fromString("rw-------")));
        }
        return Files.newBufferedWriter(file, StandardCharsets.UTF_8);
    }

    /** Resolves a caller-supplied file name inside {@code baseDir}; rejects paths that escape it. */
    public static Path confined(Path baseDir, String name) {
        Path base = baseDir.toAbsolutePath().normalize();
        Path resolved = base.resolve(name).normalize();
        if (!resolved.startsWith(base) || resolved.equals(base)) {
            throw new IllegalArgumentException("File must be inside " + base + ": " + name);
        }
        try {
            // Symbolic links must not lead outside the base directory either.
            Files.createDirectories(base);
            Path realBase = base.toRealPath();
            Path existing = resolved.getParent();
            while (!Files.exists(existing)) {
                existing = existing.getParent();
            }
            if (!existing.toRealPath().startsWith(realBase)) {
                throw new IllegalArgumentException("File must be inside " + base + ": " + name);
            }
            Files.createDirectories(resolved.getParent());
            if (!resolved.getParent().toRealPath().startsWith(realBase) || Files.isSymbolicLink(resolved)) {
                throw new IllegalArgumentException("File must be inside " + base + ": " + name);
            }
        } catch (IOException e) {
            throw new IllegalArgumentException("Invalid file: " + name, e);
        }
        return resolved;
    }
}
