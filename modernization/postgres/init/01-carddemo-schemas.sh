#!/usr/bin/env bash
# ADR-0004: one database, one schema and one login role per service; a role can only touch its own schema.
# Runs once, from docker-entrypoint-initdb.d, when the data directory is first initialised.
# Each role's password is read from <secrets>/<service>/spring.datasource.password, the same file the service
# imports with spring.config.import=configtree (written by carddemo-entrypoint.sh in Compose, by the tests otherwise).
set -euo pipefail

SECRETS_DIR="${CARDDEMO_SECRETS_DIR:-/run/secrets/carddemo}"
SERVICES=(auth account card transaction batch)

psql -v ON_ERROR_STOP=1 --username "$POSTGRES_USER" --dbname "$POSTGRES_DB" <<-SQL
	REVOKE ALL ON DATABASE "$POSTGRES_DB" FROM PUBLIC;
	REVOKE ALL ON DATABASE postgres FROM PUBLIC;
	REVOKE ALL ON DATABASE template1 FROM PUBLIC;
	REVOKE ALL ON SCHEMA public FROM PUBLIC;
SQL

for svc in "${SERVICES[@]}"; do
  pw_file="$SECRETS_DIR/$svc/spring.datasource.password"
  if [[ ! -s "$pw_file" ]]; then
    echo "carddemo: missing $pw_file" >&2
    exit 1
  fi
  # The password is read by psql itself (\set with backquotes), never passed on a command line (ps / /proc).
  psql -v ON_ERROR_STOP=1 --username "$POSTGRES_USER" --dbname "$POSTGRES_DB" \
       -v role="carddemo_$svc" -v schema="$svc" -v pw_file="$pw_file" -v db="$POSTGRES_DB" <<-'SQL'
	\set pw `cat :'pw_file'`
	CREATE ROLE :"role" LOGIN PASSWORD :'pw' NOSUPERUSER NOCREATEDB NOCREATEROLE;
	GRANT CONNECT ON DATABASE :"db" TO :"role";
	CREATE SCHEMA :"schema" AUTHORIZATION :"role";
	REVOKE ALL ON SCHEMA :"schema" FROM PUBLIC;
	ALTER ROLE :"role" IN DATABASE :"db" SET search_path = :"schema";
SQL
  echo "carddemo: schema $svc owned by carddemo_$svc"
done
