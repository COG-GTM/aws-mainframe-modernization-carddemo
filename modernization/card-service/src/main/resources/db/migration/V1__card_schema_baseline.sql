-- card-service baseline (ADR-0004, ADR-0012). The schema and its owning role are created by
-- postgres/init/01-carddemo-schemas.sh; this migration proves the role owns it and starts the per-schema
-- Flyway history. Owned data: CARDDATA (CVACT02Y).
COMMENT ON SCHEMA card IS 'CardDemo card-service: CARDDATA (CVACT02Y)';
