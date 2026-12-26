import react from '@vitejs/plugin-react';
import { defineConfig } from 'vitest/config';

// `npm run dev` expects pollen-rock on this port. The proxy keeps the browser's
// Host header, because the server only answers pages from its own address.
const server = { target: 'http://127.0.0.1:8000', changeOrigin: false };

export default defineConfig({
  base: '/next/',
  plugins: [react()],
  server: { proxy: { '^/(?!next/|@)': server } },
  test: {
    globalSetup: 'tests/compile-server.ts',
    include: ['src/**/*.test.ts', 'tests/integration/**/*.test.ts'],
    testTimeout: 30_000,
    hookTimeout: 30_000,
  },
});
