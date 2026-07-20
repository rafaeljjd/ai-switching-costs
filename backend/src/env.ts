/** Runtime configuration. Everything is env-driven so the same image runs in dev and production. */

function required(name: string, fallback?: string): string {
  const value = process.env[name] ?? fallback;
  if (value === undefined || value === '') {
    throw new Error(`Missing required environment variable ${name}`);
  }
  return value;
}

const isProduction = process.env.NODE_ENV === 'production';

export const env = {
  isProduction,
  host: process.env.HOST ?? '0.0.0.0',
  port: Number(process.env.PORT ?? 8787),

  /** SQLite file. Put this on an encrypted volume — see README, "Encryption at rest". */
  databasePath: process.env.DATABASE_PATH ?? './data/study.db',

  /** Where the served hot-config JSON is read from. Edited during the run to patch selector drift. */
  configPath: process.env.CONFIG_PATH ?? './config/remote-config.json',

  /** Admin API token. Required in production; dev gets a loud default. */
  adminToken: required('ADMIN_TOKEN', isProduction ? undefined : 'dev-admin-token-change-me'),

  /**
   * Origins allowed to call the API. The extension's origin is
   * chrome-extension://<id>, which is only known after the first load — set it
   * before the pilot. Empty means "reflect any origin", which is acceptable in
   * dev only.
   */
  allowedOrigins: (process.env.ALLOWED_ORIGINS ?? '').split(',').filter(Boolean),

  /** Randomization block size. Must be even so arms stay balanced within a block. */
  blockSize: Number(process.env.BLOCK_SIZE ?? 4),

  /** Directory holding database backups, scanned by the withdrawal purge job. */
  backupDir: process.env.BACKUP_DIR ?? './backups',

  logLevel: process.env.LOG_LEVEL ?? (isProduction ? 'info' : 'debug'),
} as const;
