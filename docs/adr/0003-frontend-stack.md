# ADR-0003: Frontend stack: React 18, TypeScript, Vite, generated API client

## Status
Accepted (plan step s2.1)

## Context
d-ui-style: same 17 screens and flow with a modern web look. The old Java branch had no UI; its REST contract drifted
from what clients expected (id serialisation, L3).

## Decision
- React 18.3 + TypeScript 5 (strict) + Vite 5, React Router 6 (data routers), Node 20 LTS.
- One screen component per BMS mapset under `frontend/src/screens/<MAPSET>/`, keeping field order, labels and
  messages; shared layout reproduces the COTTL01Y title/date/time header.
- API client generated from the committed OpenAPI specs with `openapi-typescript` (types) and `openapi-fetch`
  (calls) into `frontend/src/api/<service>/`. CI regenerates and fails on a diff, and each service has a test that
  its live `/v3/api-docs` equals the committed spec.
- Styling: CSS modules with design tokens; no 3270 colours; accessible labels and focus handling.
- Unit tests with Vitest + Testing Library; flow tests with Playwright (ADR-0013).

## Consequences
Contract changes surface as a failing client diff. The SPA is served by nginx (`web`), which proxies `/api/v1/**`.
