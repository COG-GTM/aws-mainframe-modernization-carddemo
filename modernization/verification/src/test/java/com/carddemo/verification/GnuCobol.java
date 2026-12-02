package com.carddemo.verification;

import com.carddemo.common.testsupport.CarddemoPaths;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;

/**
 * The GnuCOBOL reference (ADR-0013, prior-work-lessons section 7.1): unmodified COBOL from {@code app/cbl} compiled with
 * {@code cobc -x -std=ibm -fsign=EBCDIC -I app/cpy} plus the checked-in shims of {@code src/test/cobol}, run with
 * DD names bound through {@code DD_<name>} and the clock frozen at the Control-M business date.
 */
final class GnuCobol {

    static final String COBC = "cobc";
    /** POSTTRAN/INTCALC business date of the sample data (INTCALC PARM 2022071800). */
    static final String CURRENT_DATE = "2022/07/18 00:00:00.00";
    static final Path REPO = CarddemoPaths.find("app").getParent();
    static final Path SHIMS = CarddemoPaths.find("modernization/verification/src/test/cobol");

    record Run(int exitCode, String output) {
    }

    private GnuCobol() {
    }

    static boolean available() {
        try {
            return new ProcessBuilder(COBC, "--version").redirectErrorStream(true).start().waitFor() == 0;
        } catch (IOException e) {
            return false;
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            return false;
        }
    }

    /** Compiles an executable from {@code sources} (the first is the main program; .cbl or .c). */
    static Path compile(Path outDir, String name, List<Path> sources) throws IOException, InterruptedException {
        return compile(outDir, name, sources, List.of());
    }

    /** As {@link #compile(Path, String, List)}, with copybook shim directories searched before app/cpy. */
    static Path compile(Path outDir, String name, List<Path> sources, List<Path> includes)
            throws IOException, InterruptedException {
        Files.createDirectories(outDir);
        Path exe = outDir.resolve(name);
        List<String> command = new ArrayList<>(List.of(COBC, "-x", "-std=ibm", "-fsign=EBCDIC"));
        includes.forEach(i -> command.addAll(List.of("-I", i.toString())));
        command.addAll(List.of("-I", REPO.resolve("app/cpy").toString(), "-o", exe.toString()));
        sources.forEach(s -> command.add(s.toString()));
        Run run = exec(command, Map.of(), null, outDir);
        if (run.exitCode() != 0) {
            throw new IllegalStateException("cobc failed for " + name + ":\n" + run.output());
        }
        return exe;
    }

    /** Runs a compiled program; {@code dds} binds each DD name to a path, {@code sysin} feeds ACCEPT FROM SYSIN. */
    static Run run(Path exe, Map<String, Path> dds, String sysin) throws IOException, InterruptedException {
        Map<String, String> env = new java.util.HashMap<>();
        env.put("COB_CURRENT_DATE", CURRENT_DATE);
        // LINE SEQUENTIAL records keep their trailing spaces, as the app/data/ASCII files and the s3.4 unloader do
        env.put("COB_LS_FIXED", "TRUE");
        dds.forEach((dd, path) -> env.put("DD_" + dd, path.toString()));
        return exec(List.of(exe.toString()), env, sysin, exe.getParent());
    }

    static Run exec(List<String> command, Map<String, String> env, String stdin, Path dir)
            throws IOException, InterruptedException {
        ProcessBuilder builder = new ProcessBuilder(command).directory(dir.toFile()).redirectErrorStream(true);
        builder.environment().putAll(env);
        Path log = Files.createTempFile(dir, "run", ".log");
        builder.redirectOutput(log.toFile());
        Process process = builder.start();
        try (var in = process.getOutputStream()) {
            if (stdin != null) {
                in.write(stdin.getBytes(StandardCharsets.ISO_8859_1));
            }
        }
        if (!process.waitFor(10, TimeUnit.MINUTES)) {
            process.destroyForcibly();
            throw new IllegalStateException("timed out: " + command);
        }
        String output = Files.readString(log, StandardCharsets.ISO_8859_1);
        Files.delete(log);
        return new Run(process.exitValue(), output);
    }

    /**
     * A KSDS as GnuCOBOL holds it: an indexed file loaded (IDCAMS REPRO) from a line-sequential copy, key at
     * {@code keyOffset}.
     */
    static void loadKsds(Path work, String name, Path lineSequential, Path ksds, int lrecl, int keyOffset, int keyLength)
            throws IOException, InterruptedException {
        loadKsds(work, name, lineSequential, ksds, lrecl, keyOffset, keyLength, -1, 0);
    }

    /** As {@link #loadKsds(Path, String, Path, Path, int, int, int)}, with an alternate key WITH DUPLICATES (AIX). */
    static void loadKsds(Path work, String name, Path lineSequential, Path ksds, int lrecl, int keyOffset, int keyLength,
                         int altOffset, int altLength) throws IOException, InterruptedException {
        Path exe = compile(work, "LD" + name, List.of(write(work, "LD" + name, repro(lrecl, keyOffset, keyLength,
                altOffset, altLength, true))));
        Run run = run(exe, Map.of("INFILE", lineSequential, "KSDSFILE", ksds), null);
        if (run.exitCode() != 0) {
            throw new IllegalStateException("KSDS load " + name + " failed:\n" + run.output());
        }
    }

    /** Unloads a KSDS in key order to a line-sequential file (the s3.4 unloader's ASCII form). */
    static void unloadKsds(Path work, String name, Path ksds, Path lineSequential, int lrecl, int keyOffset,
                           int keyLength) throws IOException, InterruptedException {
        unloadKsds(work, name, ksds, lineSequential, lrecl, keyOffset, keyLength, -1, 0);
    }

    /** As {@link #unloadKsds(Path, String, Path, Path, int, int, int)}, for a KSDS loaded with an alternate key. */
    static void unloadKsds(Path work, String name, Path ksds, Path lineSequential, int lrecl, int keyOffset,
                           int keyLength, int altOffset, int altLength) throws IOException, InterruptedException {
        Path exe = compile(work, "UL" + name, List.of(write(work, "UL" + name, repro(lrecl, keyOffset, keyLength,
                altOffset, altLength, false))));
        Files.createDirectories(lineSequential.getParent());
        Run run = run(exe, Map.of("INFILE", lineSequential, "KSDSFILE", ksds), null);
        if (run.exitCode() != 0) {
            throw new IllegalStateException("KSDS unload " + name + " failed:\n" + run.output());
        }
    }

    private static Path write(Path dir, String name, String source) throws IOException {
        Path path = dir.resolve(name + ".cbl");
        Files.writeString(path, source.replace("@NAME@", name), StandardCharsets.ISO_8859_1);
        return path;
    }

    /** IDCAMS REPRO between a line-sequential file and an indexed file, either direction. */
    private static String repro(int lrecl, int keyOffset, int keyLength, int altOffset, int altLength,
                                boolean load) {
        String prefix = keyOffset == 0 ? "" : "           05 FILLER              PIC X(" + keyOffset + ").\n";
        int rest = lrecl - keyOffset - keyLength;
        String suffix = rest == 0 ? "" : "           05 FILLER              PIC X(" + rest + ").\n";
        String altSelect = "";
        if (altOffset >= 0) {
            if (altOffset < keyOffset + keyLength) {
                throw new IllegalArgumentException("alternate key must follow the record key");
            }
            int gap = altOffset - keyOffset - keyLength;
            int tail = lrecl - altOffset - altLength;
            suffix = (gap == 0 ? "" : "           05 FILLER              PIC X(" + gap + ").\n")
                    + "           05 KSDS-ALT-KEY        PIC X(" + altLength + ").\n"
                    + (tail == 0 ? "" : "           05 FILLER              PIC X(" + tail + ").\n");
            altSelect = "\n                  ALTERNATE RECORD KEY IS KSDS-ALT-KEY WITH DUPLICATES";
        }
        String open = load ? "OPEN INPUT LS-FILE OUTPUT KSDS-FILE" : "OPEN INPUT KSDS-FILE OUTPUT LS-FILE";
        String read = load ? "READ LS-FILE" : "READ KSDS-FILE NEXT";
        String write = load ? "WRITE KSDS-REC FROM LS-REC" : "WRITE LS-REC FROM KSDS-REC";
        return """
                       IDENTIFICATION DIVISION.
                       PROGRAM-ID. @NAME@.
                       ENVIRONMENT DIVISION.
                       INPUT-OUTPUT SECTION.
                       FILE-CONTROL.
                           SELECT LS-FILE ASSIGN TO INFILE
                                  ORGANIZATION IS LINE SEQUENTIAL
                                  FILE STATUS IS LS-STATUS.
                           SELECT KSDS-FILE ASSIGN TO KSDSFILE
                                  ORGANIZATION IS INDEXED
                                  ACCESS MODE IS SEQUENTIAL
                                  RECORD KEY IS KSDS-KEY%s
                                  FILE STATUS IS KSDS-STATUS.
                       DATA DIVISION.
                       FILE SECTION.
                       FD  LS-FILE.
                       01  LS-REC                 PIC X(%d).
                       FD  KSDS-FILE.
                       01  KSDS-REC.
                %s           05 KSDS-KEY            PIC X(%d).
                %s       WORKING-STORAGE SECTION.
                       01  LS-STATUS              PIC XX.
                       01  KSDS-STATUS            PIC XX.
                       01  END-OF-FILE            PIC X VALUE 'N'.
                       PROCEDURE DIVISION.
                           %s
                           IF LS-STATUS NOT = '00' OR KSDS-STATUS NOT = '00'
                             DISPLAY 'OPEN ' LS-STATUS ' ' KSDS-STATUS
                             MOVE 12 TO RETURN-CODE
                             GOBACK
                           END-IF
                           PERFORM UNTIL END-OF-FILE = 'Y'
                             %s AT END MOVE 'Y' TO END-OF-FILE
                               NOT AT END
                                 %s
                                 IF LS-STATUS NOT = '00' OR KSDS-STATUS NOT = '00'
                                   DISPLAY 'WRITE ' LS-STATUS ' ' KSDS-STATUS
                                   MOVE 12 TO RETURN-CODE
                                   MOVE 'Y' TO END-OF-FILE
                                 END-IF
                             END-%s
                           END-PERFORM
                           CLOSE LS-FILE KSDS-FILE
                           GOBACK.
                """.formatted(altSelect, lrecl, prefix, keyLength, suffix, open, read, write, "READ");
    }
}
