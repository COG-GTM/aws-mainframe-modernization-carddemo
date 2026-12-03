# CardDemo frontend

React 18 + TypeScript + Vite SPA, one screen per BMS mapset (ADR-0003, architecture.md section 7).

```sh
npm ci
npx playwright install chromium   # once, for npm run e2e
npm run dev          # http://127.0.0.1:5173, proxies /api/v1/** to the services on 127.0.0.1 (api-routes.json)
npm run lint && npm run typecheck && npm test && npm run build
npm run e2e          # Playwright smoke against the Vite dev server
(cd .. && docker compose up -d --build --wait)   # full stack; `web` serves the SPA on 127.0.0.1:8080
BASE_URL=http://127.0.0.1:8080 npm run e2e   # ...or against the Compose `web` service
```

## Layout

| Path | What |
|---|---|
| `scripts/gen-bms.mjs` → `src/bms/generated/` | Field metadata (position, LENGTH, PROT/NUM/DRK/BRT/IC, caption) parsed from `app/bms/*.bms` |
| `scripts/gen-api.mjs` → `src/api/<service>/schema.d.ts` | Types from the committed OpenAPI specs in `modernization/api/<service>.json`; `src/api/client.ts` wraps them with `openapi-fetch` and the bearer token |
| `src/components/` | `BmsScreen` (header, message line, PF-key bar), `BmsField`, `usePfKeys` |
| `src/screens/registry.ts` | Screens → routes, transaction ids, roles, PF3 target |
| `src/screens/<MAPSET>/` | Migrated screens, each function tagged `@cobol <PROGRAM> <PARAGRAPH>` |
| `nginx/`, `Dockerfile` | The `web` service in `modernization/docker-compose.yml`: static build plus `/api/v1/**` proxy |

`npm run check:generated` fails when generated files are stale; run `npm run gen` after changing a BMS map or a spec.

## Conventions

- Account and card numbers never go in a URL: pass them in router `state` and request bodies.
- PF keys follow the program's `EVALUATE EIBAID`: bind only the keys it handles; anything else shows
  `Invalid key pressed. Please see below...` (`WHEN OTHER`). Enter submits the form.
- Screens not yet migrated render `PendingScreen` (the map's fields read-only, F3 back).
