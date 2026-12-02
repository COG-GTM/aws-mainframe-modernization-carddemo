/// <reference types="vitest" />
import { defineConfig } from 'vite';
import react from '@vitejs/plugin-react';
import apiRoutes from './api-routes.json' with { type: 'json' };

// In dev the SPA talks to the services directly; in Compose nginx (`web`) does the same routing.
function devProxy() {
  const host = process.env.API_HOST ?? '127.0.0.1';
  const portOverride: Record<string, string | undefined> = {
    'transaction-service': process.env.TRANSACTION_SERVICE_PORT,
  };
  return Object.fromEntries(
    apiRoutes.routes.map((r) => [
      // Same boundary as nginx (which matches the path only): `/api/v1/users`, `/api/v1/users/...`,
      // `/api/v1/users?page=2`, not `/api/v1/users-extra`.
      `^${r.prefix}([/?]|$)`,
      { target: `http://${host}:${portOverride[r.service] ?? r.port}`, changeOrigin: true },
    ]),
  );
}

export default defineConfig({
  plugins: [react()],
  server: { port: 5173, strictPort: true, proxy: devProxy() },
  preview: { port: 4173, strictPort: true },
  build: { sourcemap: true },
  test: {
    environment: 'jsdom',
    globals: true,
    setupFiles: ['./src/test/setup.ts'],
    include: ['src/**/*.test.{ts,tsx}', 'scripts/**/*.test.mjs'],
    css: { modules: { classNameStrategy: 'non-scoped' } },
  },
});
