/// <reference types="vitest" />
import { defineConfig, loadEnv } from 'vite';
import react from '@vitejs/plugin-react';
import apiRoutes from './api-routes.json' with { type: 'json' };

// In dev the SPA talks to the services directly; in Compose nginx (`web`) does the same routing.
// Port overrides come from the Compose env (`modernization/.env`, e.g. ACCOUNT_SERVICE_PORT); the shell wins, as in Compose.
function devProxy(env: Record<string, string>) {
  const host = env.API_HOST || '127.0.0.1';
  return Object.fromEntries(
    apiRoutes.routes.map((r) => {
      const port = env[`${r.service.toUpperCase().replace(/-/g, '_')}_PORT`] || r.port;
      return [
        // Same boundary as nginx (which matches the path only): `/api/v1/users`, `/api/v1/users/...`,
        // `/api/v1/users?page=2`, not `/api/v1/users-extra`.
        `^${r.prefix}([/?]|$)`,
        { target: `http://${host}:${port}`, changeOrigin: true },
      ];
    }),
  );
}

export default defineConfig(({ mode }) => ({
  plugins: [react()],
  server: { port: 5173, strictPort: true, proxy: devProxy(loadEnv(mode, '..', '')) },
  preview: { port: 4173, strictPort: true },
  build: { sourcemap: true },
  test: {
    environment: 'jsdom',
    globals: true,
    setupFiles: ['./src/test/setup.ts'],
    include: ['src/**/*.test.{ts,tsx}', 'scripts/**/*.test.mjs'],
    css: { modules: { classNameStrategy: 'non-scoped' } },
  },
}));
