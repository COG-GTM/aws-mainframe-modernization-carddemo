# ADR-0011: Runtime: Docker Compose locally, GitHub Actions CI

## Status
Accepted (plan step s2.1; decision d-deploy)

## Context
d-deploy: a local Docker Compose stack and CI; no cloud deployment in scope.

## Decision
- `modernization/docker-compose.yml`: `postgres:16` (init script creates the five schemas and roles), the five
  services (multi-stage Maven → JRE 21 images), and `web` (nginx serving the Vite build and proxying `/api/v1/**`).
  All ports bound to 127.0.0.1; credentials from `.env` (`.env.example` lists names only).
  `MAVEN_MIRROR_URL` build arg for restricted networks; `TRANSACTION_SERVICE_PORT` override for 8084 clashes.
- GitHub Actions on PRs and pushes to `main` and `migrations/**`: `inventory` (existing), `architecture`, `backend`
  (`mvn -B verify`, Java 21), `frontend` (lint, typecheck, Vitest, build, client diff), `e2e` (Compose + Playwright),
  `golden-set` (GnuCOBOL reference vs batch-service).

## Consequences
Everything runs on a developer machine; CI is the merge gate.
