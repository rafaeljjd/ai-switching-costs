import { defineConfig } from 'vitest/config';

export default defineConfig({
  test: {
    environment: 'jsdom',
    include: ['src/**/*.test.ts'],
  },
  define: {
    __BACKEND_ORIGIN__: JSON.stringify('http://localhost:8787'),
    __BUILD_MODE__: JSON.stringify('development'),
  },
});
