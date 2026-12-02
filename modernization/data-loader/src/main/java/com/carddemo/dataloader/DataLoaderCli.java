package com.carddemo.dataloader;

import com.carddemo.common.traceability.CobolSource;
import java.io.IOException;
import java.io.PrintStream;
import java.io.UncheckedIOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.sql.DriverManager;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Set;
import java.util.function.Function;
import java.util.stream.Collectors;

/**
 * {@code java -jar data-loader.jar [--source=EBCDIC|ASCII] [--replace] [--sample-users] ...}: the IDCAMS REPRO load
 * jobs as one command. Exit codes follow the JCL condition codes: 0 loaded and reconciled, 8 reconciliation mismatch,
 * 12 load stopped (nothing committed), 16 usage error.
 */
@CobolSource(program = "ACCTFILE")
@CobolSource(program = "CARDFILE")
@CobolSource(program = "CUSTFILE")
@CobolSource(program = "XREFFILE")
@CobolSource(program = "TCATBALF")
@CobolSource(program = "DISCGRP")
@CobolSource(program = "TRANTYPE")
@CobolSource(program = "TRANCATG")
@CobolSource(program = "TRANFILE")
@CobolSource(program = "DUSRSECJ")
public final class DataLoaderCli {

    static final int OK = 0;
    static final int MISMATCH = 8;
    static final int LOAD_FAILED = 12;
    static final int USAGE = 16;

    static final String USAGE_TEXT = """
            usage: data-loader [options]
              --source=EBCDIC|ASCII   copy of app/data to load (default EBCDIC, the complete set)
              --data-dir=PATH         app/data directory (default: found from the working directory)
              --jdbc-url=URL          default $CARDDEMO_DB_URL or jdbc:postgresql://localhost:5432/carddemo
              --secrets-dir=PATH      read <PATH>/<service>/spring.datasource.password (the compose secrets volume);
                                      otherwise <SERVICE>_DB_PASSWORD, e.g. ACCOUNT_DB_PASSWORD
              --replace               clear every target table children-first, then load
              --sample-users          also load USRSEC into auth.users (local only: well-known demo passwords)
              --dataset=DALYTRAN.PS   stage only DALYTRAN, next to the earlier stagings (another business day)
              --unload=DIR            unload instead (s3.4): write each loaded dataset back to DIR/<EBCDIC|ASCII>/<file>
                                      in --source's layout and compare it byte for byte with the source (g-roundtrip)
              --unload-outputs        with --unload: write the batch output datasets (TRANSACT, ACCTDATA, TCATBALF) instead, canonically
                                      encoded in key order; nothing to compare them with (s4.2 golden set)
              --golden=SPEC           compare batch outputs instead (s4.2 g-harness): every dataset listed in SPEC
                                      under --reference=DIR (GnuCOBOL) with --actual=DIR (Java), bytes and fields
            Each schema is written as its own role, carddemo_<service> (override with <SERVICE>_DB_USER).
            """;

    private DataLoaderCli() {
    }

    public static void main(String[] args) {
        System.exit(run(args, System.getenv()::get, System.out, System.err));
    }

    static int run(String[] args, Function<String, String> env, PrintStream out, PrintStream err) {
        SourceFormat format = SourceFormat.EBCDIC;
        Path dataDir = null;
        String url = env.apply("CARDDEMO_DB_URL");
        Path secrets = null;
        boolean replace = false;
        boolean sampleUsers = false;
        Path unloadDir = null;
        boolean outputs = false;
        Path golden = null;
        Path reference = null;
        Path actual = null;
        Set<String> datasets = new LinkedHashSet<>();
        boolean datasetGiven = false;
        try {
            for (String arg : args) {
                String value = arg.contains("=") ? arg.substring(arg.indexOf('=') + 1) : null;
                String name = arg.contains("=") ? arg.substring(0, arg.indexOf('=')) : arg;
                boolean flag = List.of("--replace", "--sample-users", "--unload-outputs", "--help",
                        "-h").contains(name);
                if (flag && value != null) {
                    throw new IllegalArgumentException(name + " takes no value");
                }
                if (!flag && (value == null || value.isEmpty())) {
                    throw new IllegalArgumentException(name + " needs a value (" + name + "=...)");
                }
                switch (name) {
                    case "--source" -> format = SourceFormat.valueOf(value.toUpperCase(Locale.ROOT));
                    case "--data-dir" -> dataDir = Path.of(value);
                    case "--jdbc-url" -> url = value;
                    case "--secrets-dir" -> secrets = Path.of(value);
                    case "--replace" -> replace = true;
                    case "--sample-users" -> sampleUsers = true;
                    case "--unload" -> unloadDir = Path.of(value);
                    case "--unload-outputs" -> outputs = true;
                    case "--golden" -> golden = Path.of(value);
                    case "--reference" -> reference = Path.of(value);
                    case "--actual" -> actual = Path.of(value);
                    case "--dataset" -> {
                        datasetGiven = true;
                        List.of(value.split(",")).stream().filter(n -> !n.isBlank())
                                .forEach(n -> datasets.add(n.startsWith(Datasets.E) ? n : Datasets.E + n));
                    }
                    case "--help", "-h" -> {
                        out.print(USAGE_TEXT);
                        return OK;
                    }
                    default -> throw new IllegalArgumentException("unknown option " + arg);
                }
            }
            if (sampleUsers && format == SourceFormat.ASCII) {
                throw new IllegalArgumentException("--sample-users needs --source=EBCDIC (USRSEC has no ASCII copy)");
            }
            if (outputs && unloadDir == null) {
                throw new IllegalArgumentException("--unload-outputs needs --unload=DIR");
            }
            if (golden != null && (reference == null || actual == null)) {
                throw new IllegalArgumentException("--golden needs --reference=DIR and --actual=DIR");
            }
            if (golden == null && (reference != null || actual != null)) {
                throw new IllegalArgumentException("--reference and --actual only apply to --golden");
            }
            if (outputs && format != SourceFormat.ASCII) {
                throw new IllegalArgumentException("--unload-outputs writes the GnuCOBOL (ASCII) form: use --source=ASCII");
            }
            if (unloadDir != null && replace) {
                throw new IllegalArgumentException("--replace does not apply to --unload");
            }
            // only a staging dataset loads on its own: every other dataset is the system of record
            Set<String> staging = Datasets.ALL.stream().filter(d -> d.kind() == Dataset.Kind.STAGING)
                    .map(Dataset::name).collect(Collectors.toSet());
            if (datasetGiven && (datasets.isEmpty() || !staging.containsAll(datasets))) {
                throw new IllegalArgumentException("--dataset only stages DALYTRAN.PS");
            }
            if (datasetGiven && (replace || unloadDir != null || golden != null)) {
                throw new IllegalArgumentException("--dataset stages another day: it takes no --replace, --unload or "
                        + "--golden");
            }
            if (dataDir == null && golden == null) {
                dataDir = findDataDir(Path.of("").toAbsolutePath());
            }
        } catch (IllegalArgumentException | NullPointerException e) {
            err.println("data-loader: " + (e.getMessage() == null ? "bad option value" : ReconciliationReport.mask(e.getMessage())));
            err.print(USAGE_TEXT);
            return USAGE;
        }
        if (golden != null) {
            return GoldenSetCheck.run(golden, reference, actual, out, err);
        }
        String jdbcUrl = url == null ? "jdbc:postgresql://localhost:5432/carddemo" : url;
        Path secretsDir = secrets;
        DataLoader.Connections connections = schema -> DriverManager.getConnection(jdbcUrl,
                userFor(schema, env), passwordFor(schema, env, secretsDir));
        if (outputs) {
            return unloadOutputs(new DataUnloader.Options(dataDir, format, sampleUsers, unloadDir, true), connections,
                    out, err);
        }
        if (unloadDir != null) {
            return unload(new DataUnloader.Options(dataDir, format, sampleUsers, unloadDir), connections, out, err);
        }
        DataLoader.Options options = new DataLoader.Options(dataDir, format, replace, sampleUsers, datasets);
        try {
            List<DatasetReport> reports = new DataLoader(options, connections).run();
            ReconciliationReport.print(reports, format, out);
            return ReconciliationReport.allOk(reports) ? OK : MISMATCH;
        } catch (LoadException e) {
            err.println(e.committed()
                    ? "data-loader: load stopped, data may be committed; rerun with --replace: " + ReconciliationReport.mask(e.getMessage())
                    : "data-loader: load stopped, nothing committed: " + ReconciliationReport.mask(e.getMessage()));
            return LOAD_FAILED;
        } catch (UncheckedIOException e) {
            err.println("data-loader: load stopped, nothing committed: " + e.getMessage());
            return LOAD_FAILED;
        }
    }

    /**
     * The path as the OS resolves it: its longest existing prefix by {@link Path#toRealPath} (symlinks, then
     * {@code ..}), the rest lexically.
     */
    static Path resolved(Path path) throws IOException {
        Path absolute = path.toAbsolutePath();
        for (int n = absolute.getNameCount(); n > 0; n--) {
            Path prefix = absolute.getRoot().resolve(absolute.subpath(0, n));
            if (Files.exists(prefix)) {
                Path real = prefix.toRealPath();
                return n == absolute.getNameCount() ? real
                        : real.resolve(absolute.subpath(n, absolute.getNameCount())).normalize();
            }
        }
        return absolute.normalize();
    }

    /** {@code --unload-outputs}: writes the batch output datasets; there is no source to compare them with. */
    @CobolSource(program = "TRANBKP", note = "REPRO TRANSACT KSDS to a sequential copy")
    static int unloadOutputs(DataUnloader.Options options, DataLoader.Connections connections, PrintStream out,
                             PrintStream err) {
        try {
            for (DataUnloader.Unloaded u : new DataUnloader(options, connections).run()) {
                out.printf("unloaded %s: %d records to %s%n", u.dataset().name(), u.records(), u.file());
            }
            return OK;
        } catch (LoadException | UncheckedIOException e) {
            err.println("data-loader: unload stopped: " + ReconciliationReport.mask(e.getMessage()));
            return LOAD_FAILED;
        }
    }

    /** {@code --unload}: writes the files, then compares each with its source; 8 if any byte differs. */
    @CobolSource(program = "TRANBKP")
    static int unload(DataUnloader.Options options, DataLoader.Connections connections, PrintStream out,
                      PrintStream err) {
        try {
            Path sourceDir = resolved(options.dataDir().resolve(options.format().directory()));
            Path outDir = resolved(options.outDir().resolve(options.format().directory()));
            if (outDir.equals(sourceDir) || Files.isDirectory(outDir) && Files.isSameFile(outDir, sourceDir)) {
                err.println("data-loader: --unload must not be the data directory: the unload would overwrite the"
                        + " files it is compared with");
                return USAGE;
            }
            // read before anything is written: a swapped --unload path cannot fake the comparison
            java.util.Map<Path, byte[]> sources = new java.util.HashMap<>();
            java.util.Set<Path> unreadable = new java.util.HashSet<>();
            try (java.util.stream.Stream<Path> files = Files.list(
                    options.dataDir().resolve(options.format().directory()))) {
                java.util.Set<Path> unloadedNames = new DataUnloader(options, connections).selected().stream()
                        .map(d -> Path.of(d.file(options.format())).getFileName())
                        .collect(java.util.stream.Collectors.toSet());
                for (Path f : files.filter(f -> unloadedNames.contains(f.getFileName()))
                        .filter(Files::isRegularFile).toList()) {
                    try {
                        sources.put(f.getFileName(), Files.readAllBytes(f));
                    } catch (IOException e) {
                        // only a dataset that is unloaded needs it: reported then
                        unreadable.add(f.getFileName());
                    }
                }
            }
            List<RoundTripCheck.Result> results = new java.util.ArrayList<>();
            java.util.Map<String, com.carddemo.common.cobol.record.RecordLayout> layouts = new java.util.TreeMap<>();
            for (DataUnloader.Unloaded u : new DataUnloader(options, connections).run()) {
                Path name = Path.of(u.file()).getFileName();
                byte[] sourceBytes = sources.get(name);
                if (unreadable.contains(name)) {
                    err.println("data-loader: " + u.file() + " is not readable: reported as missing");
                }
                results.add(RoundTripCheck.compare(u.dataset(), DataLoader.codec(u.dataset(), options.dataDir(),
                        options.format(), layouts), options.format(), u.file(), sourceBytes, u.bytes()));
            }
            RoundTripCheck.print(results, options.format(), out);
            out.printf("unloaded to %s%n", options.outDir().resolve(options.format().directory()));
            return RoundTripCheck.allOk(results) ? OK : MISMATCH;
        } catch (LoadException | UncheckedIOException e) {
            err.println("data-loader: unload stopped: " + ReconciliationReport.mask(e.getMessage()));
            return LOAD_FAILED;
        } catch (IOException e) {
            err.println("data-loader: unload stopped: " + e.getMessage());
            return LOAD_FAILED;
        }
    }

    static String userFor(String schema, Function<String, String> env) {
        String user = env.apply(schema.toUpperCase(Locale.ROOT) + "_DB_USER");
        return user == null || user.isBlank() ? "carddemo_" + schema : user;
    }

    static String passwordFor(String schema, Function<String, String> env, Path secretsDir) {
        if (secretsDir != null) {
            try {
                return trimTrailingNewLine(Files.readString(
                        secretsDir.resolve(schema).resolve("spring.datasource.password"), StandardCharsets.UTF_8));
            } catch (IOException e) {
                throw new LoadException("cannot read the " + schema + " password from " + secretsDir, e);
            }
        }
        String password = env.apply(schema.toUpperCase(Locale.ROOT) + "_DB_PASSWORD");
        if (password == null || password.isEmpty()) {
            throw new LoadException("no password for role carddemo_" + schema + ": set "
                    + schema.toUpperCase(Locale.ROOT) + "_DB_PASSWORD or --secrets-dir");
        }
        return password;
    }

    /** As Spring's config tree and the role init script read the file: only one trailing line end is dropped. */
    static String trimTrailingNewLine(String value) {
        String trimmed = value.endsWith("\n") ? value.substring(0, value.length() - 1) : value;
        return value.endsWith("\r\n") ? trimmed.substring(0, trimmed.length() - 1) : trimmed;
    }

    static Path findDataDir(Path start) {
        for (Path dir = start; dir != null; dir = dir.getParent()) {
            Path candidate = dir.resolve("app/data");
            if (Files.isDirectory(candidate.resolve("EBCDIC"))) {
                return candidate;
            }
        }
        throw new IllegalArgumentException("app/data not found above " + start + "; pass --data-dir");
    }
}
