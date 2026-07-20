/*
 * ============================================================================
 *  HOT-CONFIG SERVICE — patch selector drift without a Web Store release
 * ============================================================================
 *
 *  ChatGPT and Claude will both change their DOM during the study. When that
 *  happens, logging silently stops for every participant until it is fixed. A
 *  Chrome Web Store update takes days of review; editing this JSON file takes
 *  minutes and reaches every participant on their next refresh.
 *
 *  Operational procedure during the run:
 *    1. Watch GET /admin/selector-misses for a spike on a key.
 *    2. Fix the chain in config/remote-config.json.
 *    3. Bump `version`.
 *    4. Save. The next poll picks it up; no restart, no redeploy.
 *
 *  The file is re-read when its mtime changes, so step 4 really is the last
 *  step. A malformed edit is rejected and the previous good config keeps
 *  serving — a typo mid-study must not take the study offline.
 */

import { readFileSync, statSync, writeFileSync, mkdirSync } from 'node:fs';
import { dirname, resolve } from 'node:path';
import { createHash } from 'node:crypto';
import { FALLBACK_CONFIG, remoteConfigSchema, type RemoteConfig } from '@switching-costs/shared';

export interface ConfigSnapshot {
  config: RemoteConfig;
  etag: string;
  /** True when we are serving the bundled fallback because the file is missing or invalid. */
  degraded: boolean;
}

export class ConfigService {
  private snapshot: ConfigSnapshot;
  private lastMtimeMs = -1;
  private readonly path: string;
  private readonly log: (level: 'warn' | 'info', message: string) => void;

  constructor(path: string, log: (level: 'warn' | 'info', message: string) => void = () => {}) {
    this.path = path;
    this.log = log;
    this.snapshot = ConfigService.snapshotOf(FALLBACK_CONFIG, true);
    this.refresh();
  }

  private static snapshotOf(config: RemoteConfig, degraded: boolean): ConfigSnapshot {
    const etag = `"${createHash('sha256').update(JSON.stringify(config)).digest('hex').slice(0, 32)}"`;
    return { config, etag, degraded };
  }

  /** Re-reads the file if its mtime changed. Cheap enough to call per request. */
  refresh(): ConfigSnapshot {
    let mtimeMs: number;
    try {
      mtimeMs = statSync(resolve(this.path)).mtimeMs;
    } catch {
      if (!this.snapshot.degraded) {
        this.log('warn', `Config file ${this.path} is unreadable; serving bundled fallback.`);
      }
      this.snapshot = ConfigService.snapshotOf(FALLBACK_CONFIG, true);
      return this.snapshot;
    }

    if (mtimeMs === this.lastMtimeMs) return this.snapshot;

    try {
      const parsed = remoteConfigSchema.parse(JSON.parse(readFileSync(resolve(this.path), 'utf8')));

      if (!this.snapshot.degraded && parsed.version < this.snapshot.config.version) {
        // Version going backwards is almost always a bad merge or an
        // accidental revert. Refuse it rather than shipping stale selectors.
        this.log(
          'warn',
          `Config version ${parsed.version} is older than the served ${this.snapshot.config.version}; ignoring.`,
        );
        this.lastMtimeMs = mtimeMs;
        return this.snapshot;
      }

      this.lastMtimeMs = mtimeMs;
      this.snapshot = ConfigService.snapshotOf(parsed, false);
      this.log('info', `Loaded hot-config version ${parsed.version}.`);
    } catch (error) {
      // Keep serving the last good config. A typo must not take logging down
      // for every participant simultaneously.
      this.lastMtimeMs = mtimeMs;
      this.log('warn', `Config file is invalid; keeping previous config. ${String(error).slice(0, 200)}`);
    }

    return this.snapshot;
  }

  current(): ConfigSnapshot {
    return this.refresh();
  }
}

/** Writes the bundled fallback out as a starting point for the served file. */
export function writeDefaultConfigFile(path: string): void {
  const target = resolve(path);
  mkdirSync(dirname(target), { recursive: true });
  writeFileSync(target, `${JSON.stringify(FALLBACK_CONFIG, null, 2)}\n`, 'utf8');
}
