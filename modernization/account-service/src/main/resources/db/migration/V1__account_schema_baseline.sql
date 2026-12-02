-- account-service baseline (ADR-0004, ADR-0012). The schema and its owning role are created by
-- postgres/init/01-carddemo-schemas.sh; this migration proves the role owns it and starts the per-schema
-- Flyway history. Owned data: CUSTDATA (CVCUS01Y), ACCTDATA (CVACT01Y), CARDXREF (CVACT03Y) + posting ledger.
COMMENT ON SCHEMA account IS 'CardDemo account-service: CUSTDATA (CVCUS01Y), ACCTDATA (CVACT01Y), CARDXREF (CVACT03Y) + posting ledger';
