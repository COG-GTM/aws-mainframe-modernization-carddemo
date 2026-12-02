-- s4.3: the DALYTRAN record a posting came from (batch.dalytran_input job_instance_id, record_seq). A replay is only
-- the same record on a restart; the same TRAN-ID from another record is CBTRN02C's duplicate TRANSACT WRITE
-- (`2900-WRITE-TRANSACTION-FILE`, status 22) and is refused. NULL only for rows posted before this column existed.
ALTER TABLE posting_outbox
    ADD COLUMN source_job_instance_id BIGINT,
    ADD COLUMN source_record_seq      INTEGER;
