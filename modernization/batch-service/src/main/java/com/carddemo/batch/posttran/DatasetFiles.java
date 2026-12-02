package com.carddemo.batch.posttran;

import com.carddemo.common.traceability.NoCobolSource;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.ByteBuffer;
import java.nio.channels.SeekableByteChannel;
import java.nio.file.FileAlreadyExistsException;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.nio.file.StandardOpenOption;
import java.nio.file.attribute.PosixFilePermissions;
import java.util.ArrayDeque;
import java.util.Deque;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;
import java.util.UUID;

/** File access for DDs bound to paths: whole-file reads, atomic owner-only replacement, and DD identity checks. */
@NoCobolSource(reason = "dataset I/O for DDs bound to files")
public final class DatasetFiles {

    private DatasetFiles() {
    }

    public static byte[] read(String dd, Path path) {
        try {
            return Files.readAllBytes(path);
        } catch (IOException e) {
            throw new UncheckedIOException(dd + " " + path, e);
        }
    }

    /** No two DDs may name the same file or a directory holding another's file (symlinks and .. resolved). */
    public static void checkDistinct(Map<String, Path> dds) {
        Map<Path, String> seen = new LinkedHashMap<>();
        dds.forEach((dd, path) -> {
            Path id = identity(path);
            seen.forEach((other, otherDd) -> {
                if (other.startsWith(id) || id.startsWith(other)) {
                    throw new IllegalStateException("DD " + dd + " names the same dataset as DD " + otherDd
                            + " or a directory holding it: " + path);
                }
            });
            seen.put(id, dd);
        });
    }

    private static Path identity(Path path) {
        Path existing = path.toAbsolutePath();
        Deque<Path> missing = new ArrayDeque<>();
        try {
            while (existing.getParent() != null && !Files.exists(existing)) {
                missing.push(existing.getFileName());
                existing = existing.getParent();
            }
            Path identity = existing.toRealPath();
            for (Path name : missing) {
                identity = identity.resolve(name);
            }
            return identity.normalize();
        } catch (IOException e) {
            throw new UncheckedIOException(path.toString(), e);
        }
    }

    /** The dataset appears complete or not at all; owner-only, it holds account data. */
    public static void write(Path dataset, byte[] bytes) {
        Path path;
        try {
            // a symlinked DD names its target: replace the target, not the link
            path = Files.isSymbolicLink(dataset) ? dataset.toRealPath() : dataset;
        } catch (IOException e) {
            throw new UncheckedIOException("cannot resolve " + dataset, e);
        }
        Path dir = path.toAbsolutePath().getParent();
        Path temp = null;
        try {
            Files.createDirectories(dir);
            temp = dir.resolve("." + UUID.randomUUID() + ".new");
            try (SeekableByteChannel channel = Files.newByteChannel(temp, Set.of(StandardOpenOption.CREATE_NEW,
                    StandardOpenOption.WRITE, LinkOption.NOFOLLOW_LINKS),
                    PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rw-------")))) {
                ByteBuffer buffer = ByteBuffer.wrap(bytes);
                while (buffer.hasRemaining()) {
                    channel.write(buffer);
                }
            }
            Files.move(temp, path, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE);
        } catch (FileAlreadyExistsException e) {
            throw new UncheckedIOException("cannot replace " + path + " (a directory?)", e);
        } catch (IOException e) {
            throw new UncheckedIOException("cannot write " + path, e);
        } finally {
            if (temp != null) {
                try {
                    Files.deleteIfExists(temp);
                } catch (IOException ignored) {
                    // the write failure is reported
                }
            }
        }
    }
}
