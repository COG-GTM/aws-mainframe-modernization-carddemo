#!/usr/bin/env bash
# Prints every Compose service's health and each service's /actuator/health; exits non-zero unless all are UP.
set -euo pipefail
cd "$(dirname "$0")/.."

# Port overrides may live in .env (read by Compose); the environment wins, as in Compose.
if [[ -f .env ]]; then
  while IFS='=' read -r key value; do
    [[ "$key" =~ ^[A-Z_]+_PORT$ && -n "$value" && -z "${!key:-}" ]] && export "$key=$value"
  done < <(grep -E '^[A-Z_]+_PORT=' .env)
fi

declare -A ports=(
  [auth-service]="${AUTH_SERVICE_PORT:-8081}"
  [account-service]="${ACCOUNT_SERVICE_PORT:-8082}"
  [card-service]="${CARD_SERVICE_PORT:-8083}"
  [transaction-service]="${TRANSACTION_SERVICE_PORT:-8084}"
  [batch-service]="${BATCH_SERVICE_PORT:-8085}"
)

docker compose ps --format '{{.Service}}\t{{.State}}\t{{.Health}}\t{{.Ports}}'
status=0
for svc in auth-service account-service card-service transaction-service batch-service; do
  url="http://127.0.0.1:${ports[$svc]}/actuator/health"
  body="$(curl -fsS "$url" || true)"
  printf '%-20s %s %s\n' "$svc" "$url" "${body:-<no response>}"
  [[ "$body" == *'"status":"UP"'* ]] || status=1
done
unhealthy="$(docker compose ps --format '{{.Service}} {{.Health}}' | awk '$2 != "healthy" {print $1}')"
if [[ -n "$unhealthy" ]]; then
  echo "not healthy: $unhealthy"
  status=1
fi
exit $status
