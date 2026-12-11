package com.carddemo.batch.intcalc.job;

import com.carddemo.batch.intcalc.domain.Account;
import com.carddemo.batch.intcalc.domain.CardXref;
import com.carddemo.batch.intcalc.domain.DisclosureGroup;
import com.carddemo.batch.intcalc.domain.DisclosureGroupKey;
import com.carddemo.batch.intcalc.domain.TranCatBalance;
import com.carddemo.batch.intcalc.domain.Transaction;
import com.carddemo.batch.intcalc.record.CobolFields;
import com.carddemo.batch.intcalc.record.RecordCodecs;
import com.carddemo.batch.intcalc.repository.AccountRepository;
import com.carddemo.batch.intcalc.repository.CardXrefRepository;
import com.carddemo.batch.intcalc.repository.DisclosureGroupRepository;
import com.carddemo.batch.intcalc.repository.FileStatusException;
import com.carddemo.batch.intcalc.repository.TranCatBalanceSource;
import com.carddemo.batch.intcalc.repository.TransactionSink;
import java.math.BigDecimal;
import java.time.Clock;
import java.time.LocalDateTime;
import java.util.List;
import java.util.Locale;
import java.util.Optional;
import java.util.function.Supplier;
import java.util.logging.Logger;

/**
 * Port of CBACT04C (INTCALC job step): reads the transaction category balances in account order,
 * posts one interest transaction per category with a non-zero disclosure-group rate and, on each
 * account break and at end of file, adds the accumulated interest to the account balance and
 * zeroes the cycle credit/debit. Method names follow the COBOL paragraphs.
 */
public final class InterestCalculationJob {

    private static final Logger LOG = Logger.getLogger(InterestCalculationJob.class.getName());

    static final String INTEREST_TRAN_TYPE_CD = "01";
    static final int INTEREST_TRAN_CAT_CD = 5;
    static final String INTEREST_TRAN_SOURCE = "System";
    private static final int TRANID_SUFFIX_LIMIT = 1_000_000;
    private static final String READ_TCATBAL_ERROR = "ERROR READING TRANSACTION CATEGORY FILE";

    private final TranCatBalanceSource tcatbalFile;
    private final CardXrefRepository xrefFile;
    private final DisclosureGroupRepository discgrpFile;
    private final AccountRepository accountFile;
    private final TransactionSink transactFile;
    private final FeeCalculator feeCalculator;
    private final Clock clock;
    private final String parmDate;

    private Account account;
    private CardXref xref;
    private BigDecimal totalInt = BigDecimal.ZERO.setScale(2);
    private int tranIdSuffix;
    private long recordCount;
    private long transactionsWritten;
    private long accountsUpdated;

    public InterestCalculationJob(TranCatBalanceSource tcatbalFile, CardXrefRepository xrefFile,
                                  DisclosureGroupRepository discgrpFile, AccountRepository accountFile,
                                  TransactionSink transactFile, FeeCalculator feeCalculator, Clock clock,
                                  String parmDate) {
        if (parmDate == null || parmDate.isEmpty() || parmDate.length() > 10) {
            throw new IllegalArgumentException("PARM-DATE must be 1-10 characters, got: " + parmDate);
        }
        this.tcatbalFile = tcatbalFile;
        this.xrefFile = xrefFile;
        this.discgrpFile = discgrpFile;
        this.accountFile = accountFile;
        this.transactFile = transactFile;
        this.feeCalculator = feeCalculator;
        this.clock = clock;
        this.parmDate = CobolFields.alnum(parmDate, 10);
    }

    public JobResult run() {
        LOG.info("START OF EXECUTION OF PROGRAM CBACT04C");
        boolean firstTime = true;
        long lastAcctNum = -1;
        // 1000-TCATBALF-GET-NEXT
        Optional<TranCatBalance> next = io(READ_TCATBAL_ERROR, tcatbalFile::next);
        while (next.isPresent()) {
            TranCatBalance tranCatBal = next.get();
            recordCount++;
            LOG.fine(() -> RecordCodecs.formatTranCatBalance(tranCatBal));
            if (tranCatBal.acctId() != lastAcctNum) {
                if (firstTime) {
                    firstTime = false;
                } else {
                    updateAccount();
                }
                totalInt = BigDecimal.ZERO.setScale(2);
                lastAcctNum = tranCatBal.acctId();
                account = getAcctData(tranCatBal.acctId());
                xref = getXrefData(tranCatBal.acctId());
            }
            DisclosureGroupKey key = new DisclosureGroupKey(
                    account.getGroupId(), tranCatBal.tranTypeCd(), tranCatBal.tranCatCd());
            DisclosureGroup group = getInterestRate(key);
            if (group.intRate().signum() != 0) {
                computeInterest(tranCatBal, group);
                feeCalculator.computeFees(tranCatBal, account, group);
            }
            next = io(READ_TCATBAL_ERROR, tcatbalFile::next);
        }
        if (!firstTime) {
            updateAccount();
        }
        LOG.info("END OF EXECUTION OF PROGRAM CBACT04C");
        return new JobResult(recordCount, transactionsWritten, accountsUpdated);
    }

    /** 1050-UPDATE-ACCOUNT. */
    private void updateAccount() {
        account.setCurrBal(CobolFields.truncate(account.getCurrBal().add(totalInt), 10, 2));
        account.setCurrCycCredit(BigDecimal.ZERO.setScale(2));
        account.setCurrCycDebit(BigDecimal.ZERO.setScale(2));
        io("ERROR RE-WRITING ACCOUNT FILE", () -> {
            accountFile.rewrite(account);
            return null;
        });
        accountsUpdated++;
    }

    /** 1100-GET-ACCT-DATA. */
    private Account getAcctData(long acctId) {
        Optional<Account> found = io("ERROR READING ACCOUNT FILE", () -> accountFile.findById(acctId));
        if (found.isEmpty()) {
            LOG.warning("ACCOUNT NOT FOUND: " + CobolFields.unsigned(acctId, 11));
            throw abend("ERROR READING ACCOUNT FILE", "23", null);
        }
        return found.get();
    }

    /**
     * 1110-GET-XREF-DATA. The read goes through a NONUNIQUEKEY alternate index; when more records
     * share the account id VSAM returns status 02, which CBACT04C treats as an error.
     */
    private CardXref getXrefData(long acctId) {
        List<CardXref> found = io("ERROR READING XREF FILE", () -> xrefFile.findByAccountId(acctId));
        if (found.isEmpty()) {
            LOG.warning("ACCOUNT NOT FOUND: " + CobolFields.unsigned(acctId, 11));
            throw abend("ERROR READING XREF FILE", "23", null);
        }
        if (found.size() > 1) {
            throw abend("ERROR READING XREF FILE", "02", null);
        }
        return found.get(0);
    }

    /** 1200-GET-INTEREST-RATE, falling back to 1200-A-GET-DEFAULT-INT-RATE on status 23. */
    private DisclosureGroup getInterestRate(DisclosureGroupKey key) {
        Optional<DisclosureGroup> found = io("ERROR READING DISCLOSURE GROUP FILE", () -> discgrpFile.findByKey(key));
        if (found.isPresent()) {
            return found.get();
        }
        LOG.info("DISCLOSURE GROUP RECORD MISSING");
        LOG.info("TRY WITH DEFAULT GROUP CODE");
        return getDefaultIntRate(new DisclosureGroupKey(
                DisclosureGroupKey.DEFAULT_GROUP_ID, key.tranTypeCd(), key.tranCatCd()));
    }

    /** 1200-A-GET-DEFAULT-INT-RATE. */
    private DisclosureGroup getDefaultIntRate(DisclosureGroupKey defaultKey) {
        Optional<DisclosureGroup> found = io("ERROR READING DEFAULT DISCLOSURE GROUP",
                () -> discgrpFile.findByKey(defaultKey));
        return found.orElseThrow(() -> abend("ERROR READING DEFAULT DISCLOSURE GROUP", "23", null));
    }

    /** 1300-COMPUTE-INTEREST. */
    private void computeInterest(TranCatBalance tranCatBal, DisclosureGroup group) {
        BigDecimal monthlyInt = InterestCalculator.monthlyInterest(tranCatBal.balance(), group.intRate());
        totalInt = CobolFields.truncate(totalInt.add(monthlyInt), 9, 2);
        writeTx(monthlyInt);
    }

    /** 1300-B-WRITE-TX. */
    private void writeTx(BigDecimal monthlyInt) {
        tranIdSuffix = (tranIdSuffix + 1) % TRANID_SUFFIX_LIMIT;
        String timestamp = db2FormatTimestamp(LocalDateTime.now(clock));
        Transaction tran = new Transaction(
                parmDate + CobolFields.unsigned(tranIdSuffix, 6),
                INTEREST_TRAN_TYPE_CD,
                INTEREST_TRAN_CAT_CD,
                INTEREST_TRAN_SOURCE,
                "Int. for a/c " + CobolFields.unsigned(account.getAcctId(), 11),
                monthlyInt,
                0L,
                "",
                "",
                "",
                xref.cardNum(),
                timestamp,
                timestamp);
        io("ERROR WRITING TRANSACTION RECORD", () -> {
            transactFile.write(tran);
            return null;
        });
        transactionsWritten++;
    }

    /**
     * Z-GET-DB2-FORMAT-TIMESTAMP: FUNCTION CURRENT-DATE only has hundredths of a second, which go
     * into the first two fractional digits followed by '0000'.
     */
    static String db2FormatTimestamp(LocalDateTime now) {
        return String.format(Locale.ROOT, "%04d-%02d-%02d-%02d.%02d.%02d.%02d0000",
                now.getYear(), now.getMonthValue(), now.getDayOfMonth(),
                now.getHour(), now.getMinute(), now.getSecond(), now.getNano() / 10_000_000);
    }

    /** 9910-DISPLAY-IO-STATUS formatting of the 4-character status. */
    static String displayIoStatus(String ioStatus) {
        boolean numeric = ioStatus.length() == 2 && ioStatus.chars().allMatch(Character::isDigit);
        if (!numeric || ioStatus.charAt(0) == '9') {
            return ioStatus.charAt(0) + String.format(Locale.ROOT, "%03d", ioStatus.length() > 1 ? ioStatus.charAt(1) & 0xFF : 0);
        }
        return "00" + ioStatus;
    }

    private <T> T io(String errorMessage, Supplier<T> operation) {
        try {
            return operation.get();
        } catch (FileStatusException e) {
            throw abend(errorMessage, e.getFileStatus(), e);
        }
    }

    private static BatchAbendException abend(String message, String fileStatus, Throwable cause) {
        LOG.severe(message);
        LOG.severe("FILE STATUS IS: NNNN" + displayIoStatus(fileStatus));
        LOG.severe("ABENDING PROGRAM");
        return new BatchAbendException(message, fileStatus, cause);
    }
}
