package com.carddemo.batch.intcalc;

import com.carddemo.batch.intcalc.file.FileAccountRepository;
import com.carddemo.batch.intcalc.file.FileCardXrefRepository;
import com.carddemo.batch.intcalc.file.FileDisclosureGroupRepository;
import com.carddemo.batch.intcalc.file.FileTranCatBalanceSource;
import com.carddemo.batch.intcalc.file.FileTransactionSink;
import com.carddemo.batch.intcalc.job.BatchAbendException;
import com.carddemo.batch.intcalc.job.FeeCalculator;
import com.carddemo.batch.intcalc.job.InterestCalculationJob;
import com.carddemo.batch.intcalc.job.JobResult;
import com.carddemo.batch.intcalc.repository.FileStatusException;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Clock;
import java.util.HashMap;
import java.util.Map;
import java.util.logging.Logger;
import java.util.stream.Stream;

/**
 * Command-line entry point replacing {@code //STEP15 EXEC PGM=CBACT04C,PARM='2022071800'} in INTCALC.jcl.
 * The DD names map to options; file names default to the sample files in {@code app/data/ASCII}.
 */
public final class InterestCalculatorApp {

    public static final int EXIT_OK = 0;
    public static final int EXIT_USAGE = 2;
    public static final int EXIT_ABEND = 12;

    private static final Logger LOG = Logger.getLogger(InterestCalculatorApp.class.getName());

    private static final String USAGE = String.join(System.lineSeparator(),
            "Usage: java -jar interest-calculator.jar <PARM-DATE> [options]",
            "  <PARM-DATE>             up to 10 characters, e.g. 2022071800 (prefix of every TRAN-ID)",
            "  --data-dir <dir>        directory holding the default file names below (default: .)",
            "  --tcatbal <file>        TCATBALF input (default: tcatbal.txt)",
            "  --xref <file>           XREFFILE input (default: cardxref.txt)",
            "  --discgrp <file>        DISCGRP input (default: discgrp.txt)",
            "  --acctfile <file>       ACCTFILE input (default: acctdata.txt)",
            "  --acctfile-out <file>   where rewritten accounts go (default: --acctfile, updated in place)",
            "  --transact <file>       TRANSACT output (default: transact.txt)");

    private InterestCalculatorApp() {
    }

    public static void main(String[] args) {
        System.exit(run(args, Clock.systemDefaultZone()));
    }

    public static int run(String[] args, Clock clock) {
        if (args.length == 0 || args[0].startsWith("--") || args[0].length() > 10 || args.length % 2 == 0) {
            System.err.println(USAGE);
            return EXIT_USAGE;
        }
        String parmDate = args[0];
        Map<String, String> options = new HashMap<>();
        for (int i = 1; i < args.length; i += 2) {
            options.put(args[i], args[i + 1]);
        }
        Path dataDir = Path.of(options.getOrDefault("--data-dir", "."));
        Path tcatbal = dataDir.resolve(options.getOrDefault("--tcatbal", "tcatbal.txt"));
        Path xref = dataDir.resolve(options.getOrDefault("--xref", "cardxref.txt"));
        Path discgrp = dataDir.resolve(options.getOrDefault("--discgrp", "discgrp.txt"));
        Path acctIn = dataDir.resolve(options.getOrDefault("--acctfile", "acctdata.txt"));
        Path acctOut = options.containsKey("--acctfile-out") ? Path.of(options.get("--acctfile-out")) : acctIn;
        Path transact = Path.of(options.getOrDefault("--transact", "transact.txt"));
        if (Stream.of(tcatbal, xref, discgrp, acctIn, acctOut).anyMatch(p -> samePath(p, transact))
                || Stream.of(tcatbal, xref, discgrp).anyMatch(p -> samePath(p, acctOut))) {
            System.err.println("--transact and --acctfile-out must not name another input or output file");
            return EXIT_USAGE;
        }

        boolean transactOpened = false;
        try (FileTranCatBalanceSource tcatbalFile = new FileTranCatBalanceSource(tcatbal);
             FileCardXrefRepository xrefFile = new FileCardXrefRepository(xref);
             FileDisclosureGroupRepository discgrpFile = new FileDisclosureGroupRepository(discgrp);
             FileAccountRepository accountFile = new FileAccountRepository(acctIn, acctOut)) {
            JobResult result;
            try (FileTransactionSink transactFile = new FileTransactionSink(transact)) {
                transactOpened = true;
                result = new InterestCalculationJob(tcatbalFile, xrefFile, discgrpFile, accountFile,
                        transactFile, FeeCalculator.NO_OP, clock, parmDate).run();
            }
            LOG.info(() -> "Records read: " + result.recordsRead()
                    + ", interest transactions written: " + result.transactionsWritten()
                    + ", accounts updated: " + result.accountsUpdated());
            return EXIT_OK;
        } catch (BatchAbendException | FileStatusException | IllegalArgumentException e) {
            LOG.severe(e.toString());
            if (transactOpened) {
                deleteQuietly(transact);
            }
            return EXIT_ABEND;
        }
    }

    /** Compares existing files by identity so symlinks and hard links are caught, others by normalized path. */
    private static boolean samePath(Path a, Path b) {
        try {
            return Files.exists(a) && Files.exists(b) ? Files.isSameFile(a, b)
                    : a.toAbsolutePath().normalize().equals(b.toAbsolutePath().normalize());
        } catch (IOException e) {
            return false;
        }
    }

    /** TRANSACT is allocated DISP=(NEW,CATLG,DELETE): an abend after it is opened leaves no output dataset behind. */
    private static void deleteQuietly(Path path) {
        try {
            Files.deleteIfExists(path);
        } catch (IOException e) {
            LOG.warning("Could not delete " + path + ": " + e.getMessage());
        }
    }
}
