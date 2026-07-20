import { defineConfig } from 'vitest/config';

export default defineConfig({
  plugins: [
    {
      // This Vite version predates `node:sqlite`: it strips the `node:` prefix
      // and then tries to resolve a package called "sqlite", which does not
      // exist. Hand it straight back to the Node runtime, where it is a builtin.
      name: 'externalize-node-sqlite',
      enforce: 'pre',
      resolveId(id) {
        if (id === 'node:sqlite' || id === 'sqlite') {
          return { id: 'node:sqlite', external: true };
        }
        return null;
      },
    },
  ],
  test: {
    environment: 'node',
  },
});
