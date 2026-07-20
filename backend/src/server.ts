import { readdirSync } from 'node:fs';
import { resolve } from 'node:path';
import { env } from './env.ts';
import { buildApp } from './app.ts';
import { SqliteStore } from './db/sqlite-store.ts';
import { ConfigService } from './config-service.ts';

function countBackups(): number {
  try {
    return readdirSync(resolve(env.backupDir)).filter((name) => !name.startsWith('.')).length;
  } catch {
    return 0;
  }
}

const store = new SqliteStore(env.databasePath, env.blockSize);
const configService = new ConfigService(env.configPath, (level, message) => {
  console[level === 'warn' ? 'warn' : 'log'](`[config] ${message}`);
});

const app = await buildApp({
  store,
  configService,
  adminToken: env.adminToken,
  allowedOrigins: env.allowedOrigins,
  countBackups,
  logLevel: env.logLevel,
});

if (!env.isProduction && env.adminToken === 'dev-admin-token-change-me') {
  app.log.warn('Running with the default dev admin token. Set ADMIN_TOKEN before deploying.');
}
if (env.allowedOrigins.length === 0) {
  app.log.warn('ALLOWED_ORIGINS is empty; CORS is reflecting any origin. Set it to the extension origin before the pilot.');
}

for (const signal of ['SIGTERM', 'SIGINT'] as const) {
  process.on(signal, () => {
    app.log.info(`${signal} received; closing.`);
    void app.close().then(() => {
      store.close();
      process.exit(0);
    });
  });
}

await app.listen({ host: env.host, port: env.port });
