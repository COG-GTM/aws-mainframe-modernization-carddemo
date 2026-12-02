-- s4.3: CBTRN02C 2800-UPDATE-ACCOUNT-REC through POST /internal/v1/postings (architecture.md §5 C2, ADR-0004).
-- One row per posted TRAN-ID: a replay with the same account and amount returns the stored result, the same TRAN-ID
-- with another account or amount is refused, so a daily transaction moves the account balance once.
CREATE TABLE account_postings (
    tran_id                VARCHAR(16)   NOT NULL COLLATE "C",
    acct_id                BIGINT        NOT NULL,
    amt                    NUMERIC(11,2) NOT NULL,
    curr_bal_before        NUMERIC(12,2) NOT NULL,
    curr_bal_after         NUMERIC(12,2) NOT NULL,
    curr_cyc_credit_after  NUMERIC(12,2) NOT NULL,
    curr_cyc_debit_after   NUMERIC(12,2) NOT NULL,
    posted_at              TIMESTAMPTZ   NOT NULL DEFAULT now(),
    CONSTRAINT account_postings_pk PRIMARY KEY (tran_id),
    CONSTRAINT account_postings_acct_id_pic CHECK (acct_id BETWEEN 0 AND 99999999999)
);
CREATE INDEX account_postings_acct_id ON account_postings (acct_id);
