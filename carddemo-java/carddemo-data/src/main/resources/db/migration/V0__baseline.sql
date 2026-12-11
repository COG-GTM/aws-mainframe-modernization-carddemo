-- Baseline so Flyway owns the schema from the first deploy. Core tables arrive in V1.
-- No-op on purpose: it must run as an application user that does not own the public schema.
SELECT 1;
