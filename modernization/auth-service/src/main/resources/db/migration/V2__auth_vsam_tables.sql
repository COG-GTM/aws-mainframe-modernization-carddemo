-- s3.1: USRSEC KSDS cluster as a table (ADR-0004, ADR-0008, ADR-0012).
-- Field-by-field mapping, nullability and lossy conversions: docs/migration/copybook-to-schema.md.

-- AWS.M2.CARDDEMO.USRSEC.VSAM.KSDS (DUSRSECJ.jcl: KEYS(8,0)), record CSUSR01Y SEC-USER-DATA.
-- Read by COSGN00C `READ-USER-SEC-FILE`, browsed by COUSR00C, written by COUSR01C `WRITE-USER-SEC-FILE`,
-- rewritten by COUSR02C, deleted by COUSR03C. User ids mix letters and digits, so ASCII byte order matters (L12).
-- SEC-USR-PWD (clear text) is not stored: password_hash holds its BCrypt hash instead (ADR-0008, L33).
-- password_case_folded: true for hashes the loader made from the upper-cased migrated password (COSGN00C
-- `PROCESS-ENTER-KEY` upper-cases the input); false after any later password write (architecture.md §10).
-- token_version: bumped on type/password change or delete; JWT `tv` claim checks it (architecture.md §10).
CREATE TABLE users (
    usr_id               VARCHAR(8)    COLLATE "C" NOT NULL,
    first_name           VARCHAR(20),
    last_name            VARCHAR(20),
    password_hash        VARCHAR(60)   NOT NULL,
    password_case_folded BOOLEAN       NOT NULL DEFAULT FALSE,
    usr_type             VARCHAR(1),
    token_version        BIGINT        NOT NULL DEFAULT 0,
    version              BIGINT        NOT NULL DEFAULT 0,
    CONSTRAINT users_pk PRIMARY KEY (usr_id),
    CONSTRAINT users_password_hash_bcrypt CHECK (password_hash ~ '^\$2[aby]\$[0-9]{2}\$[./A-Za-z0-9]{53}$')
);
