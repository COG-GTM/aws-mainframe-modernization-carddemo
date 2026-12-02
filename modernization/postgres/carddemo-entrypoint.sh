#!/bin/sh
# Compose entrypoint for postgres: writes the superuser and per-service DB passwords into the shared secrets volume
# on first start, then hands over to the stock entrypoint. A value set in .env (POSTGRES_PASSWORD,
# <SERVICE>_DB_PASSWORD) is used if present; otherwise a random password is generated, so a clean checkout starts
# without any committed credential (L36, L39). Existing files are kept, matching the already-initialised database.
# It also writes the service-to-service credentials (ADR-0008 / architecture §10): auth-service's signing key
# (AUTH_SIGNING_KEY, PEM PKCS#8) and one client secret per calling service (<SERVICE>_CLIENT_SECRET), stored for both
# the service and auth-service. These do not depend on the database, so they are (re)generated whenever missing.
set -eu

dir="${CARDDEMO_SECRETS_DIR:-/run/secrets/carddemo}"
service_uid=10001

random() { od -An -N24 -tx1 /dev/urandom | tr -d ' \n'; }

pgdata="${PGDATA:-/var/lib/postgresql/data}"

write_secret() { # path value-or-empty
  if [ ! -s "$1" ]; then
    if [ -s "$pgdata/PG_VERSION" ]; then
      # Roles are created only when the database is initialised; a new password would not match them.
      echo "carddemo: $1 is missing but the database already exists. Restore the carddemo-secrets volume," >&2
      echo "carddemo: or reset with 'docker compose down -v', which DELETES the database and batch datasets volumes too." >&2
      exit 1
    fi
    mkdir -p "$(dirname "$1")"
    # psql and Spring's configtree trim line endings differently, so stored values never contain CR or LF.
    if [ -n "$2" ]; then printf '%s' "$2" | tr -d '\r\n' > "$1"; else random > "$1"; fi
  fi
}

write_app_secret() { # path value-or-empty: env wins, else keep the file, else generate
  mkdir -p "$(dirname "$1")"
  if [ -n "$2" ]; then printf '%s' "$2" | tr -d '\r\n' > "$1"; elif [ ! -s "$1" ]; then random > "$1"; fi
}

umask 077
mkdir -p "$dir"
chmod 0755 "$dir"

mkdir -p "$dir/auth"
if [ -n "${AUTH_SIGNING_KEY:-}" ]; then
  printf '%s\n' "$AUTH_SIGNING_KEY" > "$dir/auth/carddemo.auth.signing-key"
elif [ ! -s "$dir/auth/carddemo.auth.signing-key" ]; then
  openssl genpkey -quiet -algorithm RSA -pkeyopt rsa_keygen_bits:2048 -out "$dir/auth/carddemo.auth.signing-key"
fi
for svc in auth account card transaction batch; do
  var="$(echo "$svc" | tr '[:lower:]' '[:upper:]')_CLIENT_SECRET"
  eval "value=\${$var:-}"
  write_app_secret "$dir/auth/carddemo.auth.clients.$svc.secret" "$value"
  mkdir -p "$dir/$svc"
  cp "$dir/auth/carddemo.auth.clients.$svc.secret" "$dir/$svc/carddemo.internal-auth.client-secret"
done
unset AUTH_SIGNING_KEY AUTH_CLIENT_SECRET ACCOUNT_CLIENT_SECRET CARD_CLIENT_SECRET TRANSACTION_CLIENT_SECRET BATCH_CLIENT_SECRET

write_secret "$dir/postgres/password" "${POSTGRES_PASSWORD:-}"
chown -R postgres:postgres "$dir/postgres"
chmod 0700 "$dir/postgres"
chmod 0400 "$dir/postgres/password"

for svc in auth account card transaction batch; do
  var="$(echo "$svc" | tr '[:lower:]' '[:upper:]')_DB_PASSWORD"
  eval "value=\${$var:-}"
  write_secret "$dir/$svc/spring.datasource.password" "$value"
  # Readable by the service's non-root user (owner) and by postgres (group) for the init script.
  chown -R "$service_uid:postgres" "$dir/$svc"
  chmod 0750 "$dir/$svc"
  chmod 0440 "$dir/$svc/spring.datasource.password"
  find "$dir/$svc" -name 'carddemo.*' -exec chmod 0400 {} +
done

unset POSTGRES_PASSWORD
export POSTGRES_PASSWORD_FILE="$dir/postgres/password"
exec docker-entrypoint.sh "$@"
