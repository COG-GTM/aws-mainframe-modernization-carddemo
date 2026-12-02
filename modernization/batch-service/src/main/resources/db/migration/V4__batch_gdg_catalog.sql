-- s4.1 batch job framework (ADR-0010, architecture.md §11, docs/migration/jcl-mapping.md).
-- GDG bases: DEFGDGB STEP05, DEFGDGD STEP10/30/50 and DALYREJS STEP05 (DEFINE GENERATIONDATAGROUP ... LIMIT SCRATCH).
-- REPTFILE also defines AWS.M2.CARDDEMO.TRANREPT with LIMIT(10); DEFGDGB defines it first with LIMIT(5) and the second
-- DEFINE fails on z/OS (duplicate), so LIMIT(5) is kept. RECFM/LRECL come from the DCB of the DD that writes (+1).
CREATE TABLE gdg_base (
    name          VARCHAR(44) PRIMARY KEY,
    gdg_limit     SMALLINT    NOT NULL CHECK (gdg_limit BETWEEN 1 AND 255),
    scratch       BOOLEAN     NOT NULL,
    record_format VARCHAR(2)  NOT NULL CHECK (record_format IN ('FB', 'LS')),
    lrecl         INTEGER     NOT NULL CHECK (lrecl BETWEEN 1 AND 32760),
    defined_by    VARCHAR(8)  NOT NULL
);

-- One row per generation. PENDING: allocated by a step of job_instance_id, not yet cataloged (a failed step keeps it
-- for its restart); CATALOGED: visible to (0)/(-n); ROLLED_OFF: beyond LIMIT (file scratched).
CREATE TABLE dataset_generation (
    id              BIGSERIAL   PRIMARY KEY,
    base            VARCHAR(44) NOT NULL REFERENCES gdg_base (name),
    generation      INTEGER     NOT NULL CHECK (generation BETWEEN 1 AND 9999),
    status          VARCHAR(10) NOT NULL CHECK (status IN ('PENDING', 'CATALOGED', 'ROLLED_OFF')),
    path            TEXT        NOT NULL,
    record_format   VARCHAR(2)  NOT NULL CHECK (record_format IN ('FB', 'LS')),
    lrecl           INTEGER     NOT NULL,
    job_instance_id BIGINT      NOT NULL REFERENCES batch_job_instance (job_instance_id),
    step_name       VARCHAR(100) NOT NULL,
    dd_name         VARCHAR(8)  NOT NULL,
    created_at      TIMESTAMP   NOT NULL DEFAULT now(),
    cataloged_at    TIMESTAMP,
    CONSTRAINT dataset_generation_number_un UNIQUE (base, generation)
);
-- A job instance writes base(+1) once; its restart reuses that generation.
CREATE UNIQUE INDEX dataset_generation_instance_un ON dataset_generation (base, job_instance_id)
    WHERE status <> 'ROLLED_OFF';

-- (0)/(-n) input references resolved for a job instance: a restart reads the generation its first execution read.
CREATE TABLE dataset_generation_use (
    job_instance_id BIGINT      NOT NULL REFERENCES batch_job_instance (job_instance_id),
    reference       VARCHAR(50) NOT NULL,
    generation_id   BIGINT      NOT NULL REFERENCES dataset_generation (id),
    CONSTRAINT dataset_generation_use_pk PRIMARY KEY (job_instance_id, reference)
);

-- Batch-owned work datasets (TRXFL, EXPORT.DATA): IDCAMS DELETE/DEFINE = delete rows, REPRO = insert in order.
CREATE TABLE work_dataset_record (
    dataset    VARCHAR(44) NOT NULL,
    record_seq INTEGER     NOT NULL CHECK (record_seq > 0),
    record     BYTEA       NOT NULL,
    CONSTRAINT work_dataset_record_pk PRIMARY KEY (dataset, record_seq)
);

INSERT INTO gdg_base (name, gdg_limit, scratch, record_format, lrecl, defined_by) VALUES
    ('AWS.M2.CARDDEMO.TRANSACT.BKUP',     5, TRUE, 'FB', 350, 'DEFGDGB'),
    ('AWS.M2.CARDDEMO.TRANSACT.DALY',     5, TRUE, 'FB', 350, 'DEFGDGB'),
    ('AWS.M2.CARDDEMO.TRANREPT',          5, TRUE, 'FB', 133, 'DEFGDGB'),
    ('AWS.M2.CARDDEMO.TCATBALF.BKUP',     5, TRUE, 'FB',  50, 'DEFGDGB'),
    ('AWS.M2.CARDDEMO.SYSTRAN',           5, TRUE, 'FB', 350, 'DEFGDGB'),
    ('AWS.M2.CARDDEMO.TRANSACT.COMBINED', 5, TRUE, 'FB', 350, 'DEFGDGB'),
    ('AWS.M2.CARDDEMO.TRANTYPE.BKUP',     5, TRUE, 'FB',  60, 'DEFGDGD'),
    ('AWS.M2.CARDDEMO.TRANCATG.PS.BKUP',  5, TRUE, 'FB',  60, 'DEFGDGD'),
    ('AWS.M2.CARDDEMO.DISCGRP.BKUP',      5, TRUE, 'FB',  50, 'DEFGDGD'),
    ('AWS.M2.CARDDEMO.DALYREJS',          5, TRUE, 'FB', 430, 'DALYREJS');
