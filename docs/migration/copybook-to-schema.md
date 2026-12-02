# Copybook → PostgreSQL schema

Plan step s3.1 (phase *Migrate VSAM data to PostgreSQL*). Every PIC field of every migrated VSAM record, its column,
type, nullability and any loss. The DDL is in each owning service's Flyway scripts (ADR-0004, ADR-0012):

| Schema | Migration | Tables |
|---|---|---|
| `auth` | [`V2__auth_vsam_tables.sql`](../../modernization/auth-service/src/main/resources/db/migration/V2__auth_vsam_tables.sql) | `users` |
| `account` | [`V2__account_vsam_tables.sql`](../../modernization/account-service/src/main/resources/db/migration/V2__account_vsam_tables.sql) | `accounts`, `customers`, `card_xref` |
| `card` | [`V2__card_vsam_tables.sql`](../../modernization/card-service/src/main/resources/db/migration/V2__card_vsam_tables.sql) | `cards` |
| `transaction` | [`V2__transaction_vsam_tables.sql`](../../modernization/transaction-service/src/main/resources/db/migration/V2__transaction_vsam_tables.sql) | `transactions`, `tran_cat_balances`, `disclosure_groups`, `tran_types`, `tran_categories` |
| `batch` | [`V5__batch_dalytran_staging.sql`](../../modernization/batch-service/src/main/resources/db/migration/V5__batch_dalytran_staging.sql) | `dalytran_input`, `dalytran_rejects` |

`scripts/schema/check_copybook_schema.py` (CI workflow `schema`) fails when a PIC field of a listed record is missing
here, a row's type or nullability differs from the DDL, a table column is undocumented, or a type breaks the rules
below. The `*SchemaIT` tests load `app/data/ASCII` into these tables on PostgreSQL 16 and check keys, order and
constraints.

## 1. Conversion rules

| Code | COBOL | Column | Rule and loss |
|---|---|---|---|
| **K** | text key `PIC X(n)` (or key part) | `VARCHAR(n) COLLATE "C"`, NOT NULL | Trailing spaces trimmed on load and padded back on export. Never NULL: an all-blank key part is stored as `''`, which sorts first, as spaces do. `COLLATE "C"` gives ASCII byte order (d-collation, L11, L12), so `ORDER BY` and keyset cursors (`>` on the key) follow the GnuCOBOL KSDS order. *Loss:* a key whose next byte after the trimmed value is below x'20' (control characters) would sort before its shorter prefix instead of after; no CardDemo key contains one. |
| **T** | text `PIC X(n)` | `VARCHAR(n)`, nullable | Trailing spaces trimmed on load; all spaces or all LOW-VALUES → NULL (L10); padded with spaces on export, or, for a loaded row, written back as the blank or LOW-VALUES form `load_source_form` recorded (s3.4). *Loss:* none for loaded rows (PostgreSQL text cannot hold x'00'; an embedded x'00' fails the load). |
| **N** | `PIC 9(n)` unsigned DISPLAY | `SMALLINT` (n ≤ 4) or `BIGINT` (n > 4), NOT NULL, `CHECK` 0 … 10ⁿ−1 | Numeric so `ORDER BY` equals KSDS order; exported and serialized zero-padded to n digits (L3). Non-numeric bytes fail the load (L21). Lossless. |
| **M** | `PIC S9(n)V99` DISPLAY | `NUMERIC(n+2,2)`, NOT NULL | Trailing overpunch sign decoded (L4). The column is sized from the picture of the field the value lands in (L2); stores into it truncate (`RoundingMode.DOWN`, L1) in Java, the column never rounds. Lossless (negative zero, which the overpunch can encode, becomes 0). |
| **D** | date `PIC X(10)` `YYYY-MM-DD` that COBOL validates (L8) | `DATE`, nullable | **Invalid-date handling:** all spaces, all zeros (`0000-00-00`, `0000000000`) or LOW-VALUES → NULL; a valid ISO date → `DATE`; anything else is a load error naming the record key and field, and the step fails (no silent coercion, L21). COACTUPC validates full dates (`EDIT-DATE-CCYYMMDD`), but COCRDUPC does not: it checks only the expiry month (1–12, `1250-EDIT-EXPIRY-MON`) and year (1950–2099, `1260-EDIT-EXPIRY-YEAR`) and `9200-WRITE-PROCESSING` rewrites them with the stored day, so it can write e.g. `2025-02-29` or `2025-04-31`. The Java card update rejects such a date instead (decision d-card-expiry-date = date-reject, COBOL defect not reproduced, residual risk R7); a CARDDATA record that already holds one fails the load. No sample card does. Export renders `YYYY-MM-DD`; NULL exports as spaces, or as the blank, zero or LOW-VALUES form `load_source_form` recorded for a loaded row (s3.4). Text compares keep COBOL semantics through `coalesce(to_char(d, 'YYYY-MM-DD'), '          ')`, e.g. CBTRN02C `1500-B-LOOKUP-ACCT` (`ACCT-EXPIRAION-DATE >= DALYTRAN-ORIG-TS (1:10)`). *Loss:* a non-blank invalid date cannot be stored. |
| **S** | timestamp `PIC X(26)` | `CHAR(26) COLLATE "C"` NOT NULL **plus** `TIMESTAMP(6)` nullable | ADR-0012 / L7: the 26 bytes are kept verbatim (file format `YYYY-MM-DD HH:MM:SS.ffffff`, DB2 format `YYYY-MM-DD-HH.MM.SS.ffffff` from CBTRN02C `Z-GET-DB2-FORMAT-TIMESTAMP`, COTRN02C `ADD-TRANSACTION`'s `YYYY-MM-DD` + 16 spaces, or blanks). The `*_at` column is parsed from either full format, or midnight for a date-only value, and is NULL otherwise; it is for display and date arithmetic only. Key-order reads and text-slice selections (TRANREPT's `INCLUDE` on bytes 1–10) use the text. Lossless. |
| **F** | `FILLER` | not stored | Export writes the FILLER bytes the producing COBOL program writes: spaces where it moves spaces or reads a space-padded record, LOW-VALUES where it `INITIALIZE`s binary zeros (CBIMPORT, L9). The golden compare masks FILLER only where the COBOL output comes from `app/data` padding (prior-work-lessons §7.4). FILLER bytes of a loaded record are kept in `load_source_form` and written back by the s3.4 unloader. |
| **P** | `SEC-USR-PWD` | `password_hash VARCHAR(60)` | Clear-text password replaced by its BCrypt hash (ADR-0008, L33). *Loss (deliberate):* the password cannot be exported. |
| **V** | `CARD-CVV-CD` | not stored | Decision d-cvv-storage = drop-cvv: PCI DSS 3.3.1.2 forbids keeping the card verification code after authorization. No screen shows it; CBEXPORT `MOVE CARD-CVV-CD TO EXP-CARD-CVV-CD` and CBIMPORT copy it, and COCRDUPC `9200-WRITE-PROCESSING` rewrites it unset (L31). The loader discards the value; export writes zero (`000` in the CARDDATA layout, binary zero in the CVEXPORT `EXP-CARD-CVV-CD` `COMP` field), and the CBEXPORT golden diff skips that field. *Loss (deliberate):* the CVV cannot be exported. Residual risk R6. |
| **R** | whole record as bytes | `BYTEA` with an `octet_length` `CHECK` | Bytes kept as read, in their code page, so rejects copy the original input (L23). Lossless. |

Keys and indexes:

- Primary key = the KSDS key (`KEYS(len offset)` in the cluster's IDCAMS JCL). Composite keys
  (TCATBALF, DISCGRP, TRANCATG) are fixed-width zero-padded numbers and `COLLATE "C"` text, so the column-wise order
  equals the byte order of the concatenated key.
- Each alternate index becomes a non-unique index on `(aix key, insert_seq)`. `insert_seq` is an identity column, so
  AIX duplicates come back in insertion order as after `UPGRADE`; the loader inserts in primary-key order, which is
  the `BLDINDEX` order (L13). CARDAIX and CXACAIX keys (account id) repeat whenever an account has more than one
  card, and the TRANSACT AIX key repeats on every blank `TRAN-PROC-TS`.
- No foreign keys: VSAM has none, and programs check lookups at run time, abending where COBOL abends (CBACT04C
  `1200-A-GET-DEFAULT-INT-RATE`, L21). The only foreign keys are between batch staging tables.
- Rewritten records (`accounts`, `customers`, `cards`, `users`, `tran_cat_balances`) carry `version` for `@Version` (ADR-0006, L18).

## 2. Field mapping

### CVACT01Y ACCOUNT-RECORD → `account.accounts`

ACCTDATA (`ACCTFILE.jcl` `KEYS(11 0)`, LRECL 300). Primary key `acct_id`.

| Field | PIC | Column | Type | Null | Conversion and loss |
|---|---|---|---|---|---|
| `ACCT-ID` | `9(11)` | `acct_id` | `BIGINT` | NOT NULL | N; primary key |
| `ACCT-ACTIVE-STATUS` | `X(01)` | `active_status` | `VARCHAR(1)` | null | T |
| `ACCT-CURR-BAL` | `S9(10)V99` | `curr_bal` | `NUMERIC(12,2)` | NOT NULL | M |
| `ACCT-CREDIT-LIMIT` | `S9(10)V99` | `credit_limit` | `NUMERIC(12,2)` | NOT NULL | M |
| `ACCT-CASH-CREDIT-LIMIT` | `S9(10)V99` | `cash_credit_limit` | `NUMERIC(12,2)` | NOT NULL | M |
| `ACCT-OPEN-DATE` | `X(10)` | `open_date` | `DATE` | null | D |
| `ACCT-EXPIRAION-DATE` | `X(10)` | `expiration_date` | `DATE` | null | D; compared as text by CBTRN02C `1500-B-LOOKUP-ACCT` |
| `ACCT-REISSUE-DATE` | `X(10)` | `reissue_date` | `DATE` | null | D |
| `ACCT-CURR-CYC-CREDIT` | `S9(10)V99` | `curr_cyc_credit` | `NUMERIC(12,2)` | NOT NULL | M |
| `ACCT-CURR-CYC-DEBIT` | `S9(10)V99` | `curr_cyc_debit` | `NUMERIC(12,2)` | NOT NULL | M |
| `ACCT-ADDR-ZIP` | `X(10)` | `addr_zip` | `VARCHAR(10)` | null | T |
| `ACCT-GROUP-ID` | `X(10)` | `group_id` | `VARCHAR(10)` | null | T; selects the DISCGRP rows; CBACT04C falls back to `DEFAULT` when none match |
| `FILLER` | `X(178)` | — | — | — | F |

| Column without a field | Type | Null | Purpose |
|---|---|---|---|
| `version` | `BIGINT` | NOT NULL | Optimistic lock for COACTUPC `9600-WRITE-PROCESSING` |

### CVCUS01Y CUSTOMER-RECORD → `account.customers`

CUSTDATA (`CUSTFILE.jcl` `KEYS(9 0)`, LRECL 500). Primary key `cust_id`.

| Field | PIC | Column | Type | Null | Conversion and loss |
|---|---|---|---|---|---|
| `CUST-ID` | `9(09)` | `cust_id` | `BIGINT` | NOT NULL | N; primary key |
| `CUST-FIRST-NAME` | `X(25)` | `first_name` | `VARCHAR(25)` | null | T |
| `CUST-MIDDLE-NAME` | `X(25)` | `middle_name` | `VARCHAR(25)` | null | T |
| `CUST-LAST-NAME` | `X(25)` | `last_name` | `VARCHAR(25)` | null | T |
| `CUST-ADDR-LINE-1` | `X(50)` | `addr_line_1` | `VARCHAR(50)` | null | T |
| `CUST-ADDR-LINE-2` | `X(50)` | `addr_line_2` | `VARCHAR(50)` | null | T |
| `CUST-ADDR-LINE-3` | `X(50)` | `addr_line_3` | `VARCHAR(50)` | null | T |
| `CUST-ADDR-STATE-CD` | `X(02)` | `addr_state_cd` | `VARCHAR(2)` | null | T |
| `CUST-ADDR-COUNTRY-CD` | `X(03)` | `addr_country_cd` | `VARCHAR(3)` | null | T |
| `CUST-ADDR-ZIP` | `X(10)` | `addr_zip` | `VARCHAR(10)` | null | T |
| `CUST-PHONE-NUM-1` | `X(15)` | `phone_num_1` | `VARCHAR(15)` | null | T; kept as entered, `(999)999-9999` in the sample data |
| `CUST-PHONE-NUM-2` | `X(15)` | `phone_num_2` | `VARCHAR(15)` | null | T |
| `CUST-SSN` | `9(09)` | `ssn` | `BIGINT` | NOT NULL | N; personal data, never logged |
| `CUST-GOVT-ISSUED-ID` | `X(20)` | `govt_issued_id` | `VARCHAR(20)` | null | T |
| `CUST-DOB-YYYY-MM-DD` | `X(10)` | `dob` | `DATE` | null | D |
| `CUST-EFT-ACCOUNT-ID` | `X(10)` | `eft_account_id` | `VARCHAR(10)` | null | T; digits in the sample data but `PIC X`, so text (leading zeros kept) |
| `CUST-PRI-CARD-HOLDER-IND` | `X(01)` | `pri_card_holder_ind` | `VARCHAR(1)` | null | T |
| `CUST-FICO-CREDIT-SCORE` | `9(03)` | `fico_credit_score` | `SMALLINT` | NOT NULL | N |
| `FILLER` | `X(168)` | — | — | — | F |

| Column without a field | Type | Null | Purpose |
|---|---|---|---|
| `version` | `BIGINT` | NOT NULL | Optimistic lock for COACTUPC `9600-WRITE-PROCESSING` |

### CVACT03Y CARD-XREF-RECORD → `account.card_xref`

CARDXREF (`XREFFILE.jcl` `KEYS(16 0)`, LRECL 50); AIX CXACAIX `KEYS(11,25)` (`XREF-ACCT-ID`, non-unique) →
index `card_xref_acct_aix (acct_id, insert_seq)`.

| Field | PIC | Column | Type | Null | Conversion and loss |
|---|---|---|---|---|---|
| `XREF-CARD-NUM` | `X(16)` | `card_num` | `VARCHAR(16) COLLATE "C"` | NOT NULL | K; primary key |
| `XREF-CUST-ID` | `9(09)` | `cust_id` | `BIGINT` | NOT NULL | N |
| `XREF-ACCT-ID` | `9(11)` | `acct_id` | `BIGINT` | NOT NULL | N; AIX key, repeats (COTRN02C `READ-CXACAIX-FILE`) |
| `FILLER` | `X(14)` | — | — | — | F |

| Column without a field | Type | Null | Purpose |
|---|---|---|---|
| `insert_seq` | `BIGINT` | NOT NULL | Identity; orders AIX duplicates by insertion (L13) |

### CVACT02Y CARD-RECORD → `card.cards`

CARDDATA (`CARDFILE.jcl` `KEYS(16 0)`, LRECL 150); AIX CARDAIX `KEYS(11 16)` (`CARD-ACCT-ID`, non-unique) →
index `cards_acct_aix (acct_id, insert_seq)`.

| Field | PIC | Column | Type | Null | Conversion and loss |
|---|---|---|---|---|---|
| `CARD-NUM` | `X(16)` | `card_num` | `VARCHAR(16) COLLATE "C"` | NOT NULL | K; primary key |
| `CARD-ACCT-ID` | `9(11)` | `acct_id` | `BIGINT` | NOT NULL | N; AIX key, repeats (COCRDLIC `9500-FILTER-RECORDS`) |
| `CARD-CVV-CD` | `9(03)` | — | — | — | V; not stored (d-cvv-storage, PCI DSS 3.3.1.2) |
| `CARD-EMBOSSED-NAME` | `X(50)` | `embossed_name` | `VARCHAR(50)` | null | T |
| `CARD-EXPIRAION-DATE` | `X(10)` | `expiration_date` | `DATE` | null | D |
| `CARD-ACTIVE-STATUS` | `X(01)` | `active_status` | `VARCHAR(1)` | null | T |
| `FILLER` | `X(59)` | — | — | — | F |

| Column without a field | Type | Null | Purpose |
|---|---|---|---|
| `insert_seq` | `BIGINT` | NOT NULL | Identity; orders AIX duplicates by insertion (L13) |
| `version` | `BIGINT` | NOT NULL | Optimistic lock for COCRDUPC `9200-WRITE-PROCESSING` |

### CVTRA05Y TRAN-RECORD → `transaction.transactions`

TRANSACT (`TRANFILE.jcl` `KEYS(16 0)`, LRECL 350); AIX `KEYS(26 304)` (`TRAN-PROC-TS`, non-unique, built by
TRANIDX) → index `transactions_proc_ts_aix (proc_ts, insert_seq)` on the verbatim text. Online TRAN-IDs come from
sequence `transaction.tran_id_seq` (`MAXVALUE 9999999999999999`, zero-padded to 16, L14).

| Field | PIC | Column | Type | Null | Conversion and loss |
|---|---|---|---|---|---|
| `TRAN-ID` | `X(16)` | `tran_id` | `VARCHAR(16) COLLATE "C"` | NOT NULL | K; primary key |
| `TRAN-TYPE-CD` | `X(02)` | `type_cd` | `VARCHAR(2) COLLATE "C"` | null | T; joins `tran_types` |
| `TRAN-CAT-CD` | `9(04)` | `cat_cd` | `SMALLINT` | NOT NULL | N |
| `TRAN-SOURCE` | `X(10)` | `source` | `VARCHAR(10)` | null | T |
| `TRAN-DESC` | `X(100)` | `description` | `VARCHAR(100)` | null | T |
| `TRAN-AMT` | `S9(09)V99` | `amt` | `NUMERIC(11,2)` | NOT NULL | M; COBIL00C moves the `S9(10)V99` balance into it, so the Java store truncates (L2) |
| `TRAN-MERCHANT-ID` | `9(09)` | `merchant_id` | `BIGINT` | NOT NULL | N; range-checked at the API too (L3) |
| `TRAN-MERCHANT-NAME` | `X(50)` | `merchant_name` | `VARCHAR(50)` | null | T |
| `TRAN-MERCHANT-CITY` | `X(50)` | `merchant_city` | `VARCHAR(50)` | null | T |
| `TRAN-MERCHANT-ZIP` | `X(10)` | `merchant_zip` | `VARCHAR(10)` | null | T |
| `TRAN-CARD-NUM` | `X(16)` | `card_num` | `VARCHAR(16) COLLATE "C"` | null | T |
| `TRAN-ORIG-TS` | `X(26)` | `orig_ts` | `CHAR(26) COLLATE "C"` | NOT NULL | S |
| `TRAN-PROC-TS` | `X(26)` | `proc_ts` | `CHAR(26) COLLATE "C"` | NOT NULL | S; AIX key, repeats |
| `FILLER` | `X(20)` | — | — | — | F |

| Column without a field | Type | Null | Purpose |
|---|---|---|---|
| `orig_at` | `TIMESTAMP(6)` | null | Parsed `orig_ts` (rule S) |
| `proc_at` | `TIMESTAMP(6)` | null | Parsed `proc_ts` (rule S) |
| `insert_seq` | `BIGINT` | NOT NULL | Identity; orders AIX duplicates by insertion (L13) |

### CVTRA01Y TRAN-CAT-BAL-RECORD → `transaction.tran_cat_balances`

TCATBALF (`TCATBALF.jcl` `KEYS(17 0)`, LRECL 50). Primary key `(acct_id, type_cd, cat_cd)` = `TRAN-CAT-KEY`.

| Field | PIC | Column | Type | Null | Conversion and loss |
|---|---|---|---|---|---|
| `TRANCAT-ACCT-ID` | `9(11)` | `acct_id` | `BIGINT` | NOT NULL | N; key part 1 |
| `TRANCAT-TYPE-CD` | `X(02)` | `type_cd` | `VARCHAR(2) COLLATE "C"` | NOT NULL | K; key part 2 |
| `TRANCAT-CD` | `9(04)` | `cat_cd` | `SMALLINT` | NOT NULL | N; key part 3 |
| `TRAN-CAT-BAL` | `S9(09)V99` | `balance` | `NUMERIC(11,2)` | NOT NULL | M; written by CBTRN02C `2700-UPDATE-TCATBAL` |
| `FILLER` | `X(22)` | — | — | — | F |

| Column without a field | Type | Null | Purpose |
|---|---|---|---|
| `version` | `BIGINT` | NOT NULL | Optimistic lock for `TranCatBalance` (ADR-0006), rewritten by CBTRN02C `2700-UPDATE-TCATBAL` |

### CVTRA02Y DIS-GROUP-RECORD → `transaction.disclosure_groups`

DISCGRP (`DISCGRP.jcl` `KEYS(16 0)`, LRECL 50). Primary key `(acct_group_id, type_cd, cat_cd)` = `DIS-GROUP-KEY`.

| Field | PIC | Column | Type | Null | Conversion and loss |
|---|---|---|---|---|---|
| `DIS-ACCT-GROUP-ID` | `X(10)` | `acct_group_id` | `VARCHAR(10) COLLATE "C"` | NOT NULL | K; key part 1 (`A000000000`, `DEFAULT`, `ZEROAPR` in the sample data) |
| `DIS-TRAN-TYPE-CD` | `X(02)` | `type_cd` | `VARCHAR(2) COLLATE "C"` | NOT NULL | K; key part 2 |
| `DIS-TRAN-CAT-CD` | `9(04)` | `cat_cd` | `SMALLINT` | NOT NULL | N; key part 3 |
| `DIS-INT-RATE` | `S9(04)V99` | `int_rate` | `NUMERIC(6,2)` | NOT NULL | M; annual percent, used by CBACT04C `1300-COMPUTE-INTEREST` |
| `FILLER` | `X(28)` | — | — | — | F |

### CVTRA03Y TRAN-TYPE-RECORD → `transaction.tran_types`

TRANTYPE (`TRANTYPE.jcl` `KEYS(2 0)`, LRECL 60). Primary key `type_cd`.

| Field | PIC | Column | Type | Null | Conversion and loss |
|---|---|---|---|---|---|
| `TRAN-TYPE` | `X(02)` | `type_cd` | `VARCHAR(2) COLLATE "C"` | NOT NULL | K; primary key |
| `TRAN-TYPE-DESC` | `X(50)` | `description` | `VARCHAR(50)` | null | T |
| `FILLER` | `X(08)` | — | — | — | F |

### CVTRA04Y TRAN-CAT-RECORD → `transaction.tran_categories`

TRANCATG (`TRANCATG.jcl` `KEYS(6 0)`, LRECL 60). Primary key `(type_cd, cat_cd)` = `TRAN-CAT-KEY`.

| Field | PIC | Column | Type | Null | Conversion and loss |
|---|---|---|---|---|---|
| `TRAN-TYPE-CD` | `X(02)` | `type_cd` | `VARCHAR(2) COLLATE "C"` | NOT NULL | K; key part 1 |
| `TRAN-CAT-CD` | `9(04)` | `cat_cd` | `SMALLINT` | NOT NULL | N; key part 2 |
| `TRAN-CAT-TYPE-DESC` | `X(50)` | `description` | `VARCHAR(50)` | null | T |
| `FILLER` | `X(04)` | — | — | — | F |

### CSUSR01Y SEC-USER-DATA → `auth.users`

USRSEC (`DUSRSECJ.jcl` `KEYS(8,0)`, LRECL 80). Primary key `usr_id`; user ids mix letters and digits, so the browse
order of COUSR00C depends on `COLLATE "C"` (L12).

| Field | PIC | Column | Type | Null | Conversion and loss |
|---|---|---|---|---|---|
| `SEC-USR-ID` | `X(08)` | `usr_id` | `VARCHAR(8) COLLATE "C"` | NOT NULL | K; primary key (COSGN00C `READ-USER-SEC-FILE`) |
| `SEC-USR-FNAME` | `X(20)` | `first_name` | `VARCHAR(20)` | null | T |
| `SEC-USR-LNAME` | `X(20)` | `last_name` | `VARCHAR(20)` | null | T |
| `SEC-USR-PWD` | `X(08)` | `password_hash` | `VARCHAR(60)` | NOT NULL | P; `CHECK` on the BCrypt format |
| `SEC-USR-TYPE` | `X(01)` | `usr_type` | `VARCHAR(1)` | null | T; `A` admin, `U` user; COUSR01C `PROCESS-ENTER-KEY` rejects blank on add |
| `SEC-USR-FILLER` | `X(23)` | — | — | — | F |

| Column without a field | Type | Null | Purpose |
|---|---|---|---|
| `password_case_folded` | `BOOLEAN` | NOT NULL | `true` when the loader hashed the upper-cased migrated password, so sign-on upper-cases the input; `false` after any later password write (architecture.md §10, L33) |
| `token_version` | `BIGINT` | NOT NULL | JWT `tv` claim; bumped on type or password change or delete (architecture.md §10) |
| `version` | `BIGINT` | NOT NULL | Optimistic lock for COUSR02C (L18) |

### CVTRA06Y DALYTRAN-RECORD → `batch.dalytran_input`

POSTTRAN DD `DALYTRAN` (`AWS.M2.CARDDEMO.DALYTRAN.PS`, sequential, LRECL 350), read by CBTRN02C. Staging, not a
KSDS: primary key `(job_instance_id, record_seq)` = the job run and the record's position in the file (L23).
`DALYTRAN-ID` is not unique here; duplicates are caught when CBTRN02C `2900-WRITE-TRANSACTION-FILE` writes TRANSACT.
Numeric fields that do not decode stage as NULL rather than failing the load: CBTRN02C validates the card and
account before using them, so such a record must still be rejectable with its original bytes (`raw_record`).

| Field | PIC | Column | Type | Null | Conversion and loss |
|---|---|---|---|---|---|
| `DALYTRAN-ID` | `X(16)` | `dalytran_id` | `VARCHAR(16) COLLATE "C"` | null | T |
| `DALYTRAN-TYPE-CD` | `X(02)` | `type_cd` | `VARCHAR(2) COLLATE "C"` | null | T |
| `DALYTRAN-CAT-CD` | `9(04)` | `cat_cd` | `SMALLINT` | null | N, except non-numeric bytes stage as NULL instead of failing |
| `DALYTRAN-SOURCE` | `X(10)` | `source` | `VARCHAR(10)` | null | T |
| `DALYTRAN-DESC` | `X(100)` | `description` | `VARCHAR(100)` | null | T |
| `DALYTRAN-AMT` | `S9(09)V99` | `amt` | `NUMERIC(11,2)` | null | M, except non-numeric bytes stage as NULL |
| `DALYTRAN-MERCHANT-ID` | `9(09)` | `merchant_id` | `BIGINT` | null | N, except non-numeric bytes stage as NULL |
| `DALYTRAN-MERCHANT-NAME` | `X(50)` | `merchant_name` | `VARCHAR(50)` | null | T |
| `DALYTRAN-MERCHANT-CITY` | `X(50)` | `merchant_city` | `VARCHAR(50)` | null | T |
| `DALYTRAN-MERCHANT-ZIP` | `X(10)` | `merchant_zip` | `VARCHAR(10)` | null | T |
| `DALYTRAN-CARD-NUM` | `X(16)` | `card_num` | `VARCHAR(16) COLLATE "C"` | null | T |
| `DALYTRAN-ORIG-TS` | `X(26)` | `orig_ts` | `CHAR(26) COLLATE "C"` | NOT NULL | S (text only); copied to `TRAN-ORIG-TS` by CBTRN02C |
| `DALYTRAN-PROC-TS` | `X(26)` | `proc_ts` | `CHAR(26) COLLATE "C"` | NOT NULL | S (text only); blank in the sample data |
| `FILLER` | `X(20)` | — | — | — | F in the typed columns; kept in `raw_record` |

| Column without a field | Type | Null | Purpose |
|---|---|---|---|
| `job_instance_id` | `BIGINT` | NOT NULL | Spring Batch job instance (FK `batch_job_instance`); a restart reuses the staged rows |
| `record_seq` | `INTEGER` | NOT NULL | 1-based position in the input file; processing order |
| `raw_record` | `BYTEA` | NOT NULL | R; the 350 input bytes, copied into the reject record |

### CBTRN02C REJECT-RECORD, WS-VALIDATION-TRAILER → `batch.dalytran_rejects`

POSTTRAN DD `DALYREJS` (`AWS.M2.CARDDEMO.DALYREJS(+1)`, LRECL 430), written by CBTRN02C `2500-WRITE-REJECT-REC`.
Primary key `(job_instance_id, record_seq)`, FK to the rejected `dalytran_input` row; export in `record_seq` order.

| Field | PIC | Column | Type | Null | Conversion and loss |
|---|---|---|---|---|---|
| `REJECT-TRAN-DATA` | `X(350)` | `reject_tran_data` | `BYTEA` | NOT NULL | R; the original input bytes, FILLER included (L23) |
| `VALIDATION-TRAILER` | `X(80)` | — | — | — | Stored as its two subfields below (`WS-VALIDATION-TRAILER` moved in) |
| `WS-VALIDATION-FAIL-REASON` | `9(04)` | `fail_reason` | `SMALLINT` | NOT NULL | N; 100–103, 103 overwrites 102 (L20) |
| `WS-VALIDATION-FAIL-REASON-DESC` | `X(76)` | `fail_reason_desc` | `VARCHAR(76)` | null | T |

| Column without a field | Type | Null | Purpose |
|---|---|---|---|
| `job_instance_id` | `BIGINT` | NOT NULL | Job instance of the rejected input row |
| `record_seq` | `INTEGER` | NOT NULL | Position of the rejected input record |


## 3. Not migrated here

- TRXFL (COSTM01) and EXPORT.DATA (CVEXPORT) are batch work datasets kept as files/bytes (architecture.md §5.1).
- The dataset loader ([`modernization/data-loader`](../../modernization/data-loader/README.md)) applies rules K, T,
  N, M, D, S on load. The JPA entities and Spring Data repositories over these tables (s3.2) live in each owning
  service's `domain` package; `@Version` is on users, accounts, customers, cards and tran_cat_balances, and AIX
  finders order by `(aix_key, insert_seq)`.
- `account.account_postings` (account-service V5) and `transaction.posting_outbox` (transaction-service V4) are not VSAM records: they are the idempotency rows of POSTTRAN's posting APIs (s4.3, architecture.md §5 C2), one per posted TRAN-ID. `account_postings` keeps the account and amount of CBTRN02C `2800-UPDATE-ACCOUNT-REC` with the balances it left; `posting_outbox` keeps a SHA-256 of the posted content (every DALYTRAN field and the account, not TRAN-PROC-TS), the TCATBALF balance before and after `2700-UPDATE-TCATBAL`, and the TransactionPosted event, written in the TCATBALF/TRANSACT transaction. A replay with the same content returns the stored row; other content is 409.
  The GDG catalog and batch work datasets (s4.1, `V4__batch_gdg_catalog.sql`) are not VSAM records either. A service table with no copybook is listed in the table below, with its reason, so
  the schema check accepts it without a field mapping:

| Table without a copybook | Reason |
|---|---|
| `account.account_postings` | POSTTRAN account deltas, one per posted TRAN-ID: the idempotency rows of account-service `POST /internal/v1/postings` (s4.3, below) |
| `transaction.posting_outbox` | POSTTRAN postings, one per TRAN-ID: idempotency rows and TransactionPosted outbox of transaction-service `POST /internal/v1/postings` (s4.3, below) |
| `batch.dalytran_staging` | One row per data-loader staging of DALYTRAN.PS: staging job instance, `loaded_at`, the `code_page` DALYREJS takes, and the POSTTRAN instance that claimed it with `posted_at` once it completed (s4.3, `V8__batch_dalytran_staging_runs.sql`); emptied by `data-loader --replace` |
| `batch.gdg_base` | GDG base definitions from DEFGDGB/DEFGDGD/DALYREJS `DEFINE GENERATIONDATAGROUP` (s4.1) |
| `batch.dataset_generation` | GDG generation catalog (s4.1) |
| `batch.dataset_generation_use` | GDG (0)/(-n) references resolved per job instance (s4.1) |
| `account.interest_cycles` | CBACT04C `1050-UPDATE-ACCOUNT` applied once per account and PARM-DATE month via `POST /internal/v1/interest-cycles` (s4.4, `V4__account_interest_cycles.sql`); emptied by `data-loader --replace` with `account.accounts` |
| `batch.work_dataset_record` | TRXFL and EXPORT.DATA work datasets kept as raw records (s4.1, architecture.md §5.1) |
| `batch.batch_window` | CLOSEFIL/OPENFIL batch window: one row per job instance naming the CICS files it holds closed (s4.6, architecture.md §8) |
| `account.load_source_form` | Source forms the account columns cannot hold, for the s3.4 unloader (below) |
| `auth.load_source_form` | Source forms the auth columns cannot hold, for the s3.4 unloader (below) |
| `batch.load_source_form` | Source forms the batch columns cannot hold, for the s3.4 unloader (below) |
| `card.load_source_form` | Source forms the card columns cannot hold, for the s3.4 unloader (below) |
| `transaction.load_source_form` | Source forms the transaction columns cannot hold, for the s3.4 unloader (below) |

Rules T, N, M and D load blank, zero and LOW-VALUES fields as NULL or 0, and FILLER has no column, so the loader
(s3.4) records in each schema's `load_source_form` the form it saw wherever a column cannot give the bytes back:
`SPACES`, `LOW-VALUES`, `ZEROS`, `=<text>` / `X<hex>` for any other content, per dataset (`record_key = '*'`, the
commonest form) with per-record overrides, plus the ASCII line length and terminator and TRANFILE's placeholder count.
The unloader ([`DataUnloader`](../../modernization/data-loader/README.md#unload-and-g-roundtrip)) writes the columns
through RecordCodec, then these forms. Other bytes that decode to the stored value (e.g. a non-zero zoned amount
without an overpunch) are kept as a form; a field whose bytes would not load back as the stored value stops the
load. The only fields that do not round-trip are listed in
[`reviewed-byte-exceptions.tsv`](../../modernization/data-loader/src/main/resources/com/carddemo/dataloader/reviewed-byte-exceptions.tsv).
