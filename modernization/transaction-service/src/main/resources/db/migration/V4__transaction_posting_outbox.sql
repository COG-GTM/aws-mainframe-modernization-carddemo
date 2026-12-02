-- s4.3: CBTRN02C 2700-UPDATE-TCATBAL + 2900-WRITE-TRANSACTION-FILE through POST /internal/v1/postings
-- (architecture.md §5 C2, ADR-0004). One row per posted TRAN-ID, written in the same local transaction as the
-- tran_cat_balances update and the transactions insert: it is the idempotency record (a replay with the same content
-- returns the stored result, other content is refused) and the outbox event TransactionPosted, unpublished until a
-- relay sets published_at.
CREATE TABLE posting_outbox (
    tran_id          VARCHAR(16)   NOT NULL COLLATE "C",
    acct_id          BIGINT        NOT NULL,
    type_cd          VARCHAR(2)    NOT NULL COLLATE "C",
    cat_cd           SMALLINT      NOT NULL,
    amt              NUMERIC(11,2) NOT NULL,
    content_sha256   VARCHAR(64)   NOT NULL COLLATE "C",
    tcatbal_created  BOOLEAN       NOT NULL,
    tcatbal_before   NUMERIC(11,2) NOT NULL,
    tcatbal_after    NUMERIC(11,2) NOT NULL,
    event_type       VARCHAR(40)   NOT NULL,
    payload          TEXT          NOT NULL,
    created_at       TIMESTAMPTZ   NOT NULL DEFAULT now(),
    published_at     TIMESTAMPTZ,
    CONSTRAINT posting_outbox_pk PRIMARY KEY (tran_id),
    CONSTRAINT posting_outbox_acct_id_pic CHECK (acct_id BETWEEN 0 AND 99999999999),
    CONSTRAINT posting_outbox_cat_cd_pic CHECK (cat_cd BETWEEN 0 AND 9999)
);
CREATE INDEX posting_outbox_unpublished ON posting_outbox (created_at) WHERE published_at IS NULL;
