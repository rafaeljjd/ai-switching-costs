/*
 * Development seed: writes the served config file from the bundled fallback
 * and loads placeholder gift links so the extension flow can be walked end to
 * end locally.
 *
 *   npm run seed
 *
 * The placeholder links are obviously fake and are NOT valid redemption URLs.
 * Load the real ones with POST /admin/gift-links before the pilot.
 */

import { existsSync } from 'node:fs';
import { env } from '../env.ts';
import { writeDefaultConfigFile } from '../config-service.ts';
import { SqliteStore } from '../db/sqlite-store.ts';

const force = process.argv.includes('--force');

if (!existsSync(env.configPath) || force) {
  writeDefaultConfigFile(env.configPath);
  console.log(`Wrote ${env.configPath} from the bundled fallback config.`);
} else {
  console.log(`${env.configPath} already exists; leaving it alone (pass --force to overwrite).`);
}

const store = new SqliteStore(env.databasePath, env.blockSize);

const count = Number(process.env.SEED_GIFT_LINKS ?? 25);
const urls = Array.from(
  { length: count },
  (_, index) => `https://claude.ai/gift/redeem?code=DEV-PLACEHOLDER-${String(index + 1).padStart(4, '0')}`,
);

const result = store.addGiftLinks(urls, Date.now());
console.log(`Gift links: added ${result.added}, skipped ${result.duplicates} duplicates.`);
console.log(`Unassigned pool: ${store.countUnassignedGiftLinks()}`);
console.log('\nThese are PLACEHOLDERS and will not redeem anything. Replace before the pilot.');

store.close();
