-- s4.4: CBACT04C 1050-UPDATE-ACCOUNT through POST /internal/v1/interest-cycles (architecture.md §5.2, ADR-0004).
-- One row per (account, cycle month = PARM-DATE yyyyMM): a replay with the same PARM-DATE returns the stored result,
-- another PARM-DATE in the same month is refused, so a month is charged once (L15, L22).
CREATE TABLE interest_cycles (
    acct_id          BIGINT        NOT NULL,
    cycle_month      CHAR(6)       NOT NULL COLLATE "C",
    parm_date        VARCHAR(10)   NOT NULL COLLATE "C",
    total_interest   NUMERIC(11,2) NOT NULL,
    curr_bal_before  NUMERIC(12,2) NOT NULL,
    curr_bal_after   NUMERIC(12,2) NOT NULL,
    applied_at       TIMESTAMPTZ   NOT NULL DEFAULT now(),
    CONSTRAINT interest_cycles_pk PRIMARY KEY (acct_id, cycle_month),
    CONSTRAINT interest_cycles_acct_id_pic CHECK (acct_id BETWEEN 0 AND 99999999999),
    CONSTRAINT interest_cycles_month CHECK (cycle_month ~ '^[0-9]{6}$')
);
