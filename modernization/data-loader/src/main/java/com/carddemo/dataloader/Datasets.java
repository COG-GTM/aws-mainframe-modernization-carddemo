package com.carddemo.dataloader;

import static com.carddemo.dataloader.Column.Rule.DATE;
import static com.carddemo.dataloader.Column.Rule.MONEY;
import static com.carddemo.dataloader.Column.Rule.NUMBER;
import static com.carddemo.dataloader.Column.Rule.PASSWORD;
import static com.carddemo.dataloader.Column.Rule.TEXT;
import static com.carddemo.dataloader.Column.Rule.TIMESTAMP;
import static com.carddemo.dataloader.Column.key;
import static com.carddemo.dataloader.Column.of;

import com.carddemo.common.traceability.CobolSource;
import com.carddemo.dataloader.Dataset.Kind;
import com.carddemo.dataloader.Dataset.Table;
import com.carddemo.dataloader.Dataset.Work;
import java.util.List;
import java.util.Map;

/**
 * Every sample dataset of {@code app/data} with the IDCAMS REPRO job that loads it into its VSAM cluster, mapped to the
 * tables of {@code docs/migration/copybook-to-schema.md}. CVV ({@code CARD-CVV-CD}) is not mapped (d-cvv-storage =
 * drop-cvv).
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
@CobolSource(program = "POSTTRAN")
@CobolSource(program = "CBEXPORT")
public final class Datasets {

    private static final String E = "AWS.M2.CARDDEMO.";

    public static final Table ACCOUNTS = new Table("account", "accounts", List.of(
            key("acct_id", "ACCT-ID", NUMBER),
            of("active_status", "ACCT-ACTIVE-STATUS", TEXT),
            of("curr_bal", "ACCT-CURR-BAL", MONEY),
            of("credit_limit", "ACCT-CREDIT-LIMIT", MONEY),
            of("cash_credit_limit", "ACCT-CASH-CREDIT-LIMIT", MONEY),
            of("open_date", "ACCT-OPEN-DATE", DATE),
            of("expiration_date", "ACCT-EXPIRAION-DATE", DATE),
            of("reissue_date", "ACCT-REISSUE-DATE", DATE),
            of("curr_cyc_credit", "ACCT-CURR-CYC-CREDIT", MONEY),
            of("curr_cyc_debit", "ACCT-CURR-CYC-DEBIT", MONEY),
            of("addr_zip", "ACCT-ADDR-ZIP", TEXT),
            of("group_id", "ACCT-GROUP-ID", TEXT)), Map.of());

    public static final Table CUSTOMERS = new Table("account", "customers", List.of(
            key("cust_id", "CUST-ID", NUMBER),
            of("first_name", "CUST-FIRST-NAME", TEXT),
            of("middle_name", "CUST-MIDDLE-NAME", TEXT),
            of("last_name", "CUST-LAST-NAME", TEXT),
            of("addr_line_1", "CUST-ADDR-LINE-1", TEXT),
            of("addr_line_2", "CUST-ADDR-LINE-2", TEXT),
            of("addr_line_3", "CUST-ADDR-LINE-3", TEXT),
            of("addr_state_cd", "CUST-ADDR-STATE-CD", TEXT),
            of("addr_country_cd", "CUST-ADDR-COUNTRY-CD", TEXT),
            of("addr_zip", "CUST-ADDR-ZIP", TEXT),
            of("phone_num_1", "CUST-PHONE-NUM-1", TEXT),
            of("phone_num_2", "CUST-PHONE-NUM-2", TEXT),
            of("ssn", "CUST-SSN", NUMBER),
            of("govt_issued_id", "CUST-GOVT-ISSUED-ID", TEXT),
            of("dob", "CUST-DOB-YYYY-MM-DD", DATE),
            of("eft_account_id", "CUST-EFT-ACCOUNT-ID", TEXT),
            of("pri_card_holder_ind", "CUST-PRI-CARD-HOLDER-IND", TEXT),
            of("fico_credit_score", "CUST-FICO-CREDIT-SCORE", NUMBER)), Map.of());

    public static final Table CARD_XREF = new Table("account", "card_xref", List.of(
            key("card_num", "XREF-CARD-NUM", TEXT),
            of("cust_id", "XREF-CUST-ID", NUMBER),
            of("acct_id", "XREF-ACCT-ID", NUMBER)), Map.of());

    public static final Table CARDS = new Table("card", "cards", List.of(
            key("card_num", "CARD-NUM", TEXT),
            of("acct_id", "CARD-ACCT-ID", NUMBER),
            of("embossed_name", "CARD-EMBOSSED-NAME", TEXT),
            of("expiration_date", "CARD-EXPIRAION-DATE", DATE),
            of("active_status", "CARD-ACTIVE-STATUS", TEXT)), Map.of());

    public static final Table TRANSACTIONS = new Table("transaction", "transactions", List.of(
            key("tran_id", "TRAN-ID", TEXT),
            of("type_cd", "TRAN-TYPE-CD", TEXT),
            of("cat_cd", "TRAN-CAT-CD", NUMBER),
            of("source", "TRAN-SOURCE", TEXT),
            of("description", "TRAN-DESC", TEXT),
            of("amt", "TRAN-AMT", MONEY),
            of("merchant_id", "TRAN-MERCHANT-ID", NUMBER),
            of("merchant_name", "TRAN-MERCHANT-NAME", TEXT),
            of("merchant_city", "TRAN-MERCHANT-CITY", TEXT),
            of("merchant_zip", "TRAN-MERCHANT-ZIP", TEXT),
            of("card_num", "TRAN-CARD-NUM", TEXT),
            of("orig_ts", "TRAN-ORIG-TS", TIMESTAMP),
            of("proc_ts", "TRAN-PROC-TS", TIMESTAMP)), Map.of());

    public static final Table TRAN_CAT_BALANCES = new Table("transaction", "tran_cat_balances", List.of(
            key("acct_id", "TRANCAT-ACCT-ID", NUMBER),
            key("type_cd", "TRANCAT-TYPE-CD", TEXT),
            key("cat_cd", "TRANCAT-CD", NUMBER),
            of("balance", "TRAN-CAT-BAL", MONEY)), Map.of());

    public static final Table DISCLOSURE_GROUPS = new Table("transaction", "disclosure_groups", List.of(
            key("acct_group_id", "DIS-ACCT-GROUP-ID", TEXT),
            key("type_cd", "DIS-TRAN-TYPE-CD", TEXT),
            key("cat_cd", "DIS-TRAN-CAT-CD", NUMBER),
            of("int_rate", "DIS-INT-RATE", MONEY)), Map.of());

    public static final Table TRAN_TYPES = new Table("transaction", "tran_types", List.of(
            key("type_cd", "TRAN-TYPE", TEXT),
            of("description", "TRAN-TYPE-DESC", TEXT)), Map.of());

    public static final Table TRAN_CATEGORIES = new Table("transaction", "tran_categories", List.of(
            key("type_cd", "TRAN-TYPE-CD", TEXT),
            key("cat_cd", "TRAN-CAT-CD", NUMBER),
            of("description", "TRAN-CAT-TYPE-DESC", TEXT)), Map.of());

    public static final Table USERS = new Table("auth", "users", List.of(
            key("usr_id", "SEC-USR-ID", TEXT),
            of("first_name", "SEC-USR-FNAME", TEXT),
            of("last_name", "SEC-USR-LNAME", TEXT),
            of("password_hash", "SEC-USR-PWD", PASSWORD),
            of("usr_type", "SEC-USR-TYPE", TEXT)), Map.of("password_case_folded", Boolean.TRUE));

    public static final Work DALYTRAN_WORK = new Work("DALYTRAN.PS", List.of("DALYTRAN-ID"),
            Map.of("dalytran_amt", "DALYTRAN-AMT"), Map.of(), Map.of());

    public static final Work EXPORT_WORK = new Work("EXPORT.DATA", List.of("EXPORT-REC-TYPE", "EXPORT-SEQUENCE-NUM"),
            Map.of("exp_acct_curr_bal", "EXP-ACCT-CURR-BAL",
                    "exp_acct_credit_limit", "EXP-ACCT-CREDIT-LIMIT",
                    "exp_tran_amt", "EXP-TRAN-AMT"),
            Map.of("C", "EXPORT-CUSTOMER-DATA",
                    "A", "EXPORT-ACCOUNT-DATA",
                    "X", "EXPORT-CARD-XREF-DATA",
                    "T", "EXPORT-TRANSACTION-DATA",
                    "D", "EXPORT-CARD-DATA"),
            Map.of("D", "EXP-CARD-CVV-CD"));

    /** Load order: parents before children (reverse of the {@code --replace} clear order). */
    public static final List<Dataset> ALL = List.of(
            table(E + "ACCTDATA.PS", "acctdata.txt", "CVACT01Y", "ACCOUNT-RECORD", "ACCTFILE", ACCOUNTS),
            new Dataset(E + "ACCDATA.PS", E + "ACCDATA.PS", null, "CVACT01Y", "ACCOUNT-RECORD", "ACCTFILE",
                    Kind.ALIAS, ACCOUNTS, null),
            table(E + "CUSTDATA.PS", "custdata.txt", "CVCUS01Y", "CUSTOMER-RECORD", "CUSTFILE", CUSTOMERS),
            table(E + "CARDDATA.PS", "carddata.txt", "CVACT02Y", "CARD-RECORD", "CARDFILE", CARDS),
            table(E + "CARDXREF.PS", "cardxref.txt", "CVACT03Y", "CARD-XREF-RECORD", "XREFFILE", CARD_XREF),
            table(E + "TRANTYPE.PS", "trantype.txt", "CVTRA03Y", "TRAN-TYPE-RECORD", "TRANTYPE", TRAN_TYPES),
            table(E + "TRANCATG.PS", "trancatg.txt", "CVTRA04Y", "TRAN-CAT-RECORD", "TRANCATG", TRAN_CATEGORIES),
            table(E + "DISCGRP.PS", "discgrp.txt", "CVTRA02Y", "DIS-GROUP-RECORD", "DISCGRP", DISCLOSURE_GROUPS),
            table(E + "TCATBALF.PS", "tcatbal.txt", "CVTRA01Y", "TRAN-CAT-BAL-RECORD", "TCATBALF", TRAN_CAT_BALANCES),
            new Dataset(E + "DALYTRAN.PS.INIT", E + "DALYTRAN.PS.INIT", null, "CVTRA05Y", "TRAN-RECORD", "TRANFILE",
                    Kind.NOT_DATA, TRANSACTIONS, null),
            table(E + "USRSEC.PS", null, "CSUSR01Y", "SEC-USER-DATA", "DUSRSECJ", USERS),
            new Dataset(E + "DALYTRAN.PS", E + "DALYTRAN.PS", "dailytran.txt", "CVTRA06Y", "DALYTRAN-RECORD",
                    "POSTTRAN", Kind.STAGING, null, DALYTRAN_WORK),
            new Dataset(E + "EXPORT.DATA.PS", E + "EXPORT.DATA.PS", null, "CVEXPORT", "EXPORT-RECORD", "CBEXPORT",
                    Kind.WORK, null, EXPORT_WORK));

    /**
     * TRANSACT KSDS as a batch output: no sample file loads it, so it is only unloaded ({@code --unload-outputs}), in
     * the encoding GnuCOBOL writes for the golden-set harness (s4.2): ASCII line sequential, one 350-byte TRAN-RECORD
     * per line, in key order.
     */
    public static final Dataset TRANSACT = new Dataset(E + "TRANSACT.VSAM.KSDS", null, "transact.txt", "CVTRA05Y",
            "TRAN-RECORD", "TRANBKP", Kind.TABLE, TRANSACTIONS, null);

    /**
     * ACCTDATA and TCATBALF KSDS as POSTTRAN leaves them (s4.3): account-service and transaction-service rewrite the
     * rows, so their load source forms no longer describe them; unloaded canonically in key order like TRANSACT.
     */
    public static final Dataset ACCTDATA_OUTPUT = new Dataset(E + "ACCTDATA.VSAM.KSDS", null, "acctdata.txt",
            "CVACT01Y", "ACCOUNT-RECORD", "ACCTFILE", Kind.TABLE, ACCOUNTS, null);
    public static final Dataset TCATBAL_OUTPUT = new Dataset(E + "TCATBALF.VSAM.KSDS", null, "tcatbal.txt",
            "CVTRA01Y", "TRAN-CAT-BAL-RECORD", "TCATBALF", Kind.TABLE, TRAN_CAT_BALANCES, null);

    /** Datasets written by batch jobs and unloaded for the golden-set comparison, never loaded. */
    public static final List<Dataset> BATCH_OUTPUTS = List.of(TRANSACT, ACCTDATA_OUTPUT, TCATBAL_OUTPUT);

    private Datasets() {
    }

    private static Dataset table(String name, String asciiFile, String copybook, String record, String job,
                                 Table table) {
        return new Dataset(name, name, asciiFile, copybook, record, job, Kind.TABLE, table, null);
    }
}
