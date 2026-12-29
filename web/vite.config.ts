import react from '@vitejs/plugin-react';
import { defineConfig } from 'vitest/config';

// `npm run dev` expects pollen-rock on this port. The proxy keeps the browser's
// Host header, because the server only answers pages from its own address.
const server = { target: 'http://127.0.0.1:8000', changeOrigin: false };

export default defineConfig({
  base: '/editor/',
  plugins: [react()],
  build: {
    license: { fileName: 'licenses.md' }, // those of the libraries and fonts in `dist`, which must come with them
    chunkSizeWarningLimit: 3000, // it comes from this machine
    rolldownOptions: {
      output: {
        codeSplitting: {
          groups: [
            // One file for all languages instead of a hundred, since they are committed. Loaded with the first that is needed.
            { name: 'languages', test: /node_modules\/(?:@codemirror\/(?:lang-|legacy-modes)|@lezer\/(?!common|highlight))/ },
            // What the languages share with the editor. Otherwise it would be in their file, and that needed at once.
            { name: 'editor', test: /node_modules\/(?:@codemirror\/(?!lang-|legacy-modes)|@lezer\/(?:common|highlight)|style-mod|w3c-keyname|crelt|@marijn)/, priority: 1 },
          ],
        },
      },
    },
  },
  server: { proxy: { '^/(?!editor/|@)': server } },
  test: {
    globalSetup: 'tests/compile-server.ts',
    include: ['src/**/*.test.ts', 'tests/integration/**/*.test.ts'],
    testTimeout: 30_000,
    hookTimeout: 30_000,
  },
});
