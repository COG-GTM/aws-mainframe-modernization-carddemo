-- s4.3: one row per data-loader staging of DALYTRAN.PS (each staging is its own job instance in dalytran_input), so
-- a second business day is staged next to the first. code_page is the source the raw_record bytes were read in:
-- CBTRN02C `2500-WRITE-REJECT-REC` appends its trailer to those bytes, so DALYREJS takes the code page from here.
-- POSTTRAN claims a staging (posttran_job_instance_id) and sets posted_at when it completes; by default it reads the
-- latest staging without posted_at, and it never posts a staging that another job instance completed.
CREATE TABLE dalytran_staging (
    job_instance_id          BIGINT       NOT NULL,
    loaded_at                TIMESTAMPTZ  NOT NULL DEFAULT now(),
    code_page                VARCHAR(6)   COLLATE "C" NOT NULL,
    posttran_job_instance_id BIGINT,
    posted_at                TIMESTAMPTZ,
    CONSTRAINT dalytran_staging_pk PRIMARY KEY (job_instance_id),
    CONSTRAINT dalytran_staging_job_fk FOREIGN KEY (job_instance_id) REFERENCES batch_job_instance (job_instance_id),
    CONSTRAINT dalytran_staging_code_page CHECK (code_page IN ('ASCII', 'EBCDIC'))
);

-- rows staged before this table existed: the code page the data-loader recorded for DALYTRAN.PS (V6 SOURCE-FORMAT),
-- else read from the first byte of the first record (EBCDIC letters and digits are X'C1'-X'F9', ASCII ones < X'80')
INSERT INTO dalytran_staging (job_instance_id, code_page)
SELECT i.job_instance_id, coalesce(
           (SELECT f.form FROM load_source_form f WHERE f.dataset = 'AWS.M2.CARDDEMO.DALYTRAN.PS'
              AND f.record_key = '*' AND f.item = 'SOURCE-FORMAT' AND f.form IN ('ASCII', 'EBCDIC')),
           CASE WHEN get_byte(i.raw_record, 0) >= 128 THEN 'EBCDIC' ELSE 'ASCII' END)
FROM dalytran_input i
WHERE i.record_seq = (SELECT min(record_seq) FROM dalytran_input m WHERE m.job_instance_id = i.job_instance_id);
