package com.carddemo.batch.utility;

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

/**
 * File handling shared by the s4.6 utility and reader jobs: DD inputs read whole, outputs written owner-only through a
 * new file renamed over the DD path (DISP=(NEW,CATLG,DELETE): complete or absent), and DISP=NEW checks that no output
 * names another DD's file.
 */
@NoCobolSource(reason = "DD file handling shared by the s4.6 jobs")
public final class JobFiles {

    private JobFiles() {
    }

    public static byte[] read(String dd, Path path) {
        try {
            return Files.readAllBytes(path);
        } catch (IOException e) {
            throw new UncheckedIOException("DD " + dd + " " + path, e);
        }
    }

    /** Writes {@code bytes} so the dataset appears complete or not at all. */
    public static void write(Path path, byte[] bytes) {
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
                deleteQuietly(temp);
            }
        }
    }

    public static void delete(Path path) {
        try {
            Files.deleteIfExists(path);
        } catch (IOException e) {
            throw new UncheckedIOException("cannot delete " + path, e);
        }
    }

    public static void deleteQuietly(Path path) {
        try {
            Files.deleteIfExists(path);
        } catch (IOException ignored) {
            // the original failure is reported; a leftover output is deleted by the rerun
        }
    }

    /**
     * DISP=NEW: no output may name the file of an input or of another output, nor a directory holding one (symlinks
     * and .. resolved), so deleting or replacing it cannot touch another bound dataset.
     */
    public static void checkDistinct(Map<String, Path> inputs, Map<String, Path> outputs) {
        Map<Path, String> seen = new LinkedHashMap<>();
        inputs.forEach((dd, path) -> seen.put(identity(path), dd));
        outputs.forEach((dd, path) -> {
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

    /** The real path of the nearest existing ancestor plus the components that do not exist yet. */
    static Path identity(Path path) {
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
}
