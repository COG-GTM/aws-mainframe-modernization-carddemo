#!/usr/bin/env bash
# Compose smoke for service-to-service auth (ADR-0008 / architecture §10): /internal/v1/** needs a service JWT from
# auth-service's client-credentials endpoint, verified against its JWKS, for the right audience only.
# Client secrets come from <SERVICE>_CLIENT_SECRET (CI) or each service's secrets mount; never printed.
# It also proves the CLOSEFIL/OPENFIL batch window: every polling service reads closed-files with its own token, and
# sign-on answers 503 NOTOPEN while CLOSEFIL holds USRSEC closed.
set -euo pipefail
cd "$(dirname "$0")/.."

# Port overrides may live in .env (read by Compose); the environment wins, as in compose-health.sh.
if [[ -f .env ]]; then
  while IFS='=' read -r key value; do
    key="${key//[[:space:]]/}"; value="${value%$'\r'}"; value="${value%%[[:space:]]#*}"
    value="${value#"${value%%[![:space:]]*}"}"; value="${value%"${value##*[![:space:]]}"}"
    value="${value#[\"\']}"; value="${value%[\"\']}"
    [[ "$key" =~ ^[A-Z_]+_PORT$ && -n "$value" && -z "${!key:-}" ]] && export "$key=$value"
  done < <(grep -E '^[A-Z_]+_PORT[[:space:]]*=' .env)
fi

auth="http://127.0.0.1:${AUTH_SERVICE_PORT:-8081}"
account="http://127.0.0.1:${ACCOUNT_SERVICE_PORT:-8082}"
card="http://127.0.0.1:${CARD_SERVICE_PORT:-8083}"
batch="http://127.0.0.1:${BATCH_SERVICE_PORT:-8085}"
client_secret() { # service (auth|account|card|transaction|batch)
  local var="${1^^}_CLIENT_SECRET"
  if [[ -n "${!var:-}" ]]; then printf '%s' "${!var}"; return; fi
  docker compose exec -T "$1-service" cat /run/secrets/carddemo/carddemo.internal-auth.client-secret
}
secret="$(client_secret batch)"
fail=0

expect() { # label expected-status actual-status
  if [[ "$2" == "$3" ]]; then echo "ok   $1 -> $3"; else echo "FAIL $1 -> $3 (expected $2)"; fail=1; fi
}

# Credentials and tokens reach curl as a config on stdin, never in its arguments (visible to other host users),
# and never through an http_proxy/ALL_PROXY set in the operator's shell.
with() { # curl-config-line curl-args...
  local config="$1"; shift
  printf '%s\n' "$config" | curl --noproxy '*' -K - "$@"
}
quoted() { local s="${1//\\/\\\\}"; printf '"%s"' "${s//\"/\\\"}"; } # curl config string: escape \ and "
bearer() { printf 'header = %s' "$(quoted "Authorization: Bearer $1")"; }
basic() { printf 'user = %s' "$(quoted "${2:-batch-service}:$1")"; }
status() { with "$1" -s -o /dev/null -w '%{http_code}' "${@:2}"; }

token() { # audience [extra form fields]
  with "$(basic "$secret")" -fsS -d grant_type=client_credentials -d "audience=$1" ${2:+-d "$2"} \
    "$auth/oauth2/token" | sed -E 's/.*"access_token":"([^"]+)".*/\1/'
}

expect "no token on account-service /internal/v1" 401 "$(status "" "$account/internal/v1/smoke")"
body="$(curl --noproxy '*' -s "$account/internal/v1/smoke")"
[[ "$body" == *'"code":"NOTAUTH"'* ]] && echo "ok   401 body is the error envelope" || { echo "FAIL envelope: $body"; fail=1; }
expect "wrong client secret" 401 "$(status "$(basic "wrong-$RANDOM")" -d grant_type=client_credentials \
  -d audience=account-service "$auth/oauth2/token")"
account_token="$(token account-service)"
expect "service token, right audience (passes auth, no such endpoint)" 404 \
  "$(status "$(bearer "$account_token")" "$account/internal/v1/smoke")"
expect "service token, wrong audience on card-service" 401 \
  "$(status "$(bearer "$account_token")" "$card/internal/v1/smoke")"
expect "service token on /api/v1" 401 "$(status "$(bearer "$account_token")" "$account/api/v1/smoke")"
batch_token="$(token account-service "identity=BATCH&job_name=SMOKE&job_execution_id=1")"
expect "BATCH token for a job execution" 404 \
  "$(status "$(bearer "$batch_token")" "$account/internal/v1/smoke")"
# INTCALC's endpoint: BATCH only. An empty body is rejected by validation (400) once auth passes; nothing is applied.
cycles="$account/internal/v1/interest-cycles"
json=(-X POST -H 'Content-Type: application/json' -d '{}')
expect "interest-cycles without a token" 401 "$(status "" "${json[@]}" "$cycles")"
expect "interest-cycles, batch-service identity outside a job" 403 \
  "$(status "$(bearer "$account_token")" "${json[@]}" "$cycles")"
expect "interest-cycles, BATCH job identity (validation runs)" 400 \
  "$(status "$(bearer "$batch_token")" "${json[@]}" "$cycles")"

# Batch window (CLOSEFIL/OPENFIL): closed-files accepts the services that poll it, each with its own token.
service_token() { # client audience
  with "$(basic "$(client_secret "$1")" "$1-service")" -fsS -d grant_type=client_credentials -d "audience=$2" \
    "$auth/oauth2/token" | sed -E 's/.*"access_token":"([^"]+)".*/\1/'
}
closed="$batch/internal/v1/batch-window/closed-files"
expect "closed-files without a token" 401 "$(status "" "$closed")"
for svc in auth account transaction; do
  expect "closed-files, $svc-service token" 200 "$(status "$(bearer "$(service_token "$svc" batch-service)")" "$closed")"
done
expect "closed-files, card-service token (does not poll)" 403 \
  "$(status "$(bearer "$(service_token card batch-service)")" "$closed")"

# A fresh WINDOW identifies a new job instance, so the script can run again against the same database.
smoke_run="$(date +%s%N)"
batch_job() { docker compose exec -T batch-service java -jar /app/app.jar "--job=$1" "--param=WINDOW=smoke-$smoke_run" \
  > /dev/null; }
signon() { curl --noproxy '*' -s -o /dev/null -w '%{http_code}' -X POST -H 'Content-Type: application/json' \
  -d '{"userId":"SMOKE","password":"SMOKE"}' "$auth/api/v1/auth/signon"; }
wait_signon() { # 503|open: waits out the 5 s closed-files cache
  local code
  for _ in $(seq 1 20); do
    code="$(signon)"
    if [[ "$1" == 503 ]]; then [[ "$code" == 503 ]] && break; else [[ "$code" != 503 ]] && break; fi
    sleep 1
  done
  printf '%s' "$code"
}
code="$(wait_signon open)"
if [[ "$code" == 503 ]]; then # a batch window is open: leave it alone rather than OPENFIL an operator's CLOSEFIL
  echo "FAIL sign-on 503 before CLOSEFIL: files already closed or the closed-files poll fails; check skipped"; exit 1
fi
echo "ok   sign-on before CLOSEFIL -> $code"
batch_job CLOSEFIL
trap 'batch_job OPENFIL || true' EXIT # reopen even if a check below aborts the script
code="$(wait_signon 503)"
expect "sign-on while CLOSEFIL holds USRSEC" 503 "$code"
body="$(curl --noproxy '*' -s -X POST -H 'Content-Type: application/json' -d '{}' "$auth/api/v1/auth/signon")"
[[ "$body" == *'"code":"NOTOPEN"'* ]] && echo "ok   503 body is NOTOPEN" || { echo "FAIL NOTOPEN body: $body"; fail=1; }
trap - EXIT
batch_job OPENFIL
code="$(wait_signon open)"
[[ "$code" != 503 ]] && echo "ok   sign-on after OPENFIL -> $code" || { echo "FAIL sign-on still 503 after OPENFIL"; fail=1; }
exit "$fail"
