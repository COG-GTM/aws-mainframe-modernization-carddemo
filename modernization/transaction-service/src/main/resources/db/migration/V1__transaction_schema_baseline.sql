-- transaction-service baseline (ADR-0004, ADR-0012). The schema and its owning role are created by
-- postgres/init/01-carddemo-schemas.sh; this migration proves the role owns it and starts the per-schema
-- Flyway history. Owned data: TRANSACT (CVTRA05Y), TCATBALF (CVTRA01Y), DISCGRP (CVTRA02Y), TRANTYPE (CVTRA03Y), TRANCATG (CVTRA04Y) + outbox.
COMMENT ON SCHEMA transaction IS 'CardDemo transaction-service: TRANSACT (CVTRA05Y), TCATBALF (CVTRA01Y), DISCGRP (CVTRA02Y), TRANTYPE (CVTRA03Y), TRANCATG (CVTRA04Y) + outbox';
