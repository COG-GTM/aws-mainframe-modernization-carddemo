-- s3.1: staging for the POSTTRAN input (DALYTRAN) and reject (DALYREJS) datasets (ADR-0004, ADR-0012).
-- Field-by-field mapping, nullability and lossy conversions: docs/migration/copybook-to-schema.md.
-- Rows belong to one Spring Batch job instance, so a restart re-reads the same input and a run processes exactly
-- the records of its own DALYTRAN DD, in file order (L23).

-- DALYTRAN (POSTTRAN.jcl DD DALYTRAN, AWS.M2.CARDDEMO.DALYTRAN.PS, LRECL 350), record CVTRA06Y DALYTRAN-RECORD.
-- Read sequentially by CBTRN02C. raw_record keeps the 350 input bytes as read (either code page) so that
-- CBTRN02C `2500-WRITE-REJECT-REC` can copy them unchanged; the typed columns are decoded from it. Numeric columns
-- are NULL when their bytes are not numeric, so the record still reaches CBTRN02C `1500-VALIDATE-TRAN` (which
-- checks the card and account first) and can be rejected with its original bytes.
CREATE TABLE dalytran_input (
    job_instance_id      BIGINT        NOT NULL,
    record_seq           INTEGER       NOT NULL,
    raw_record           BYTEA         NOT NULL,
    dalytran_id          VARCHAR(16)   COLLATE "C",
    type_cd              VARCHAR(2)    COLLATE "C",
    cat_cd               SMALLINT     ,
    source               VARCHAR(10),
    description          VARCHAR(100),
    amt                  NUMERIC(11,2),
    merchant_id          BIGINT       ,
    merchant_name        VARCHAR(50),
    merchant_city        VARCHAR(50),
    merchant_zip         VARCHAR(10),
    card_num             VARCHAR(16)   COLLATE "C",
    orig_ts              CHAR(26)      COLLATE "C" NOT NULL,
    proc_ts              CHAR(26)      COLLATE "C" NOT NULL,
    CONSTRAINT dalytran_input_pk PRIMARY KEY (job_instance_id, record_seq),
    CONSTRAINT dalytran_input_job_fk FOREIGN KEY (job_instance_id) REFERENCES batch_job_instance (job_instance_id),
    CONSTRAINT dalytran_input_record_seq_positive CHECK (record_seq > 0),
    CONSTRAINT dalytran_input_raw_record_lrecl CHECK (octet_length(raw_record) = 350),
    CONSTRAINT dalytran_input_cat_cd_pic CHECK (cat_cd BETWEEN 0 AND 9999),
    CONSTRAINT dalytran_input_merchant_id_pic CHECK (merchant_id BETWEEN 0 AND 999999999)
);

-- DALYREJS (POSTTRAN.jcl DD DALYREJS, GDG AWS.M2.CARDDEMO.DALYREJS(+1), LRECL 430), CBTRN02C FD-REJS-RECORD:
-- REJECT-TRAN-DATA X(350) + VALIDATION-TRAILER X(80) = WS-VALIDATION-FAIL-REASON 9(04) +
-- WS-VALIDATION-FAIL-REASON-DESC X(76). Written by CBTRN02C `2500-WRITE-REJECT-REC`, one row per rejected input
-- record (same job instance and record_seq), in file order.
CREATE TABLE dalytran_rejects (
    job_instance_id      BIGINT        NOT NULL,
    record_seq           INTEGER       NOT NULL,
    reject_tran_data     BYTEA         NOT NULL,
    fail_reason          SMALLINT      NOT NULL,
    fail_reason_desc     VARCHAR(76),
    CONSTRAINT dalytran_rejects_pk PRIMARY KEY (job_instance_id, record_seq),
    CONSTRAINT dalytran_rejects_input_fk FOREIGN KEY (job_instance_id, record_seq)
        REFERENCES dalytran_input (job_instance_id, record_seq) ON DELETE CASCADE,
    CONSTRAINT dalytran_rejects_tran_data_lrecl CHECK (octet_length(reject_tran_data) = 350),
    CONSTRAINT dalytran_rejects_fail_reason_pic CHECK (fail_reason BETWEEN 0 AND 9999)
);
