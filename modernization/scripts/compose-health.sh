#!/usr/bin/env bash
# Prints every Compose service's health and each service's /actuator/health; exits non-zero unless all are UP.
set -euo pipefail
cd "$(dirname "$0")/.."

# Port overrides may live in .env (read by Compose); the environment wins, as in Compose.
if [[ -f .env ]]; then
  while IFS='=' read -r key value; do
    key="${key//[[:space:]]/}"; value="${value%$'\r'}"; value="${value%%[[:space:]]#*}"
    value="${value#"${value%%[![:space:]]*}"}"; value="${value%"${value##*[![:space:]]}"}"
    value="${value#[\"\']}"; value="${value%[\"\']}"
    [[ "$key" =~ ^[A-Z_]+_PORT$ && -n "$value" && -z "${!key:-}" ]] && export "$key=$value"
  done < <(grep -E '^[A-Z_]+_PORT[[:space:]]*=' .env)
fi

# Bash 3.2 compatible (stock macOS): no associative arrays.
port_of() {
  case "$1" in
    auth-service) echo "${AUTH_SERVICE_PORT:-8081}" ;;
    account-service) echo "${ACCOUNT_SERVICE_PORT:-8082}" ;;
    card-service) echo "${CARD_SERVICE_PORT:-8083}" ;;
    transaction-service) echo "${TRANSACTION_SERVICE_PORT:-8084}" ;;
    batch-service) echo "${BATCH_SERVICE_PORT:-8085}" ;;
  esac
}

docker compose ps --format '{{.Service}}\t{{.State}}\t{{.Health}}\t{{.Ports}}'
status=0
for svc in auth-service account-service card-service transaction-service batch-service; do
  url="http://127.0.0.1:$(port_of "$svc")/actuator/health"
  body="$(curl -fsS "$url" || true)"
  printf '%-20s %s %s\n' "$svc" "$url" "${body:-<no response>}"
  [[ "$body" == *'"status":"UP"'* ]] || status=1
done
# Every configured service (incl. web), so a stopped container, which `ps` omits, counts as not healthy.
services="$(docker compose config --services)"
unhealthy="$(for s in $services; do
  [[ "$(docker compose ps --format '{{.Health}}' "$s")" == healthy ]] || echo "$s"
done)"
if [[ -n "$unhealthy" ]]; then
  echo "not healthy: $unhealthy"
  status=1
fi
exit $status
