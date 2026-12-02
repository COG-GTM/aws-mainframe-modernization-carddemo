#!/usr/bin/env bash
# Compose smoke for service-to-service auth (ADR-0008 / architecture §10): /internal/v1/** needs a service JWT from
# auth-service's client-credentials endpoint, verified against its JWKS, for the right audience only.
# The batch-service client secret comes from BATCH_CLIENT_SECRET (CI) or the batch-service secrets mount; never printed.
set -euo pipefail
cd "$(dirname "$0")/.."

auth="http://127.0.0.1:${AUTH_SERVICE_PORT:-8081}"
account="http://127.0.0.1:${ACCOUNT_SERVICE_PORT:-8082}"
card="http://127.0.0.1:${CARD_SERVICE_PORT:-8083}"
secret="${BATCH_CLIENT_SECRET:-$(docker compose exec -T batch-service cat /run/secrets/carddemo/carddemo.internal-auth.client-secret)}"
fail=0

expect() { # label expected-status actual-status
  if [[ "$2" == "$3" ]]; then echo "ok   $1 -> $3"; else echo "FAIL $1 -> $3 (expected $2)"; fail=1; fi
}

status() { curl -s -o /dev/null -w '%{http_code}' "$@"; }

token() { # audience [extra form fields]
  curl -fsS -u "batch-service:$secret" -d grant_type=client_credentials -d "audience=$1" ${2:+-d "$2"} \
    "$auth/oauth2/token" | sed -E 's/.*"access_token":"([^"]+)".*/\1/'
}

expect "no token on account-service /internal/v1" 401 "$(status "$account/internal/v1/smoke")"
body="$(curl -s "$account/internal/v1/smoke")"
[[ "$body" == *'"code":"NOTAUTH"'* ]] && echo "ok   401 body is the error envelope" || { echo "FAIL envelope: $body"; fail=1; }
expect "wrong client secret" 401 "$(status -u "batch-service:wrong-$RANDOM" -d grant_type=client_credentials \
  -d audience=account-service "$auth/oauth2/token")"
account_token="$(token account-service)"
expect "service token, right audience (passes auth, no such endpoint)" 404 \
  "$(status -H "Authorization: Bearer $account_token" "$account/internal/v1/smoke")"
expect "service token, wrong audience on card-service" 401 \
  "$(status -H "Authorization: Bearer $account_token" "$card/internal/v1/smoke")"
expect "service token on /api/v1" 401 "$(status -H "Authorization: Bearer $account_token" "$account/api/v1/smoke")"
batch_token="$(token account-service "identity=BATCH&job_execution_id=1")"
expect "BATCH token for a job execution" 404 \
  "$(status -H "Authorization: Bearer $batch_token" "$account/internal/v1/smoke")"
exit "$fail"
