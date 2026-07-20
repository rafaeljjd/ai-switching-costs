/*
 * SQLite implementation of `Store`, on Node's built-in `node:sqlite`.
 *
 * Built-in rather than better-sqlite3 deliberately: no native module, no build
 * toolchain in the Docker image, nothing to recompile when Node is upgraded
 * mid-study. WAL mode, synchronous API, single process.
 */

import { DatabaseSync } from 'node:sqlite';
import { readFileSync, mkdirSync } from 'node:fs';
import { dirname, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { exportMetadataSchema } from '@switching-costs/shared';
import type { ErrorReport, ExportMetadata, StatusUpdate, UsageEvent } from '@switching-costs/shared';
import type {
  Arm,
  AssignmentRow,
  CreateParticipantInput,
  ParticipantRecord,
  Store,
  WithdrawalResult,
} from './store.ts';
import { drawNextArm, linkAssignment } from '../randomization.ts';

const here = dirname(fileURLToPath(import.meta.url));

type Row = Record<string, unknown>;

function str(row: Row, key: string): string {
  const value = row[key];
  if (typeof value !== 'string') throw new Error(`Expected string column ${key}`);
  return value;
}

function num(row: Row, key: string): number {
  const value = row[key];
  if (typeof value !== 'number') throw new Error(`Expected numeric column ${key}`);
  return value;
}

function maybeNum(row: Row, key: string): number | null {
  const value = row[key];
  return typeof value === 'number' ? value : null;
}

function toParticipant(row: Row): ParticipantRecord {
  return {
    id: str(row, 'id'),
    tokenHash: str(row, 'token_hash'),
    joinCode: str(row, 'join_code'),
    arm: str(row, 'arm') as Arm,
    blockIndex: num(row, 'block_index'),
    giftLinkId: maybeNum(row, 'gift_link_id'),
    consentVersion: str(row, 'consent_version'),
    consentedAt: num(row, 'consented_at'),
    extensionVersion: str(row, 'extension_version'),
    currentStepId: str(row, 'current_step_id'),
    createdAt: num(row, 'created_at'),
    withdrawnAt: maybeNum(row, 'withdrawn_at'),
  };
}

export class SqliteStore implements Store {
  readonly db: DatabaseSync;

  constructor(databasePath: string, blockSize: number) {
    if (databasePath !== ':memory:') {
      mkdirSync(dirname(resolve(databasePath)), { recursive: true });
    }
    this.db = new DatabaseSync(databasePath);
    this.db.exec(readFileSync(resolve(here, 'schema.sql'), 'utf8'));
    this.blockSize = blockSize;
  }

  private readonly blockSize: number;

  createParticipant(input: CreateParticipantInput): ParticipantRecord {
    // One transaction: draw the arm and create the participant together, so a
    // crash can never consume a queue slot without producing a participant.
    this.db.exec('BEGIN IMMEDIATE');
    try {
      const assignment = drawNextArm(this.db, input.createdAt, this.blockSize);

      this.db
        .prepare(
          `INSERT INTO participants
             (id, token_hash, join_code, arm, block_index, gift_link_id, consent_version,
              consented_at, extension_version, current_step_id, created_at, withdrawn_at)
           VALUES (?, ?, ?, ?, ?, NULL, ?, ?, ?, ?, ?, NULL)`,
        )
        .run(
          input.id,
          input.tokenHash,
          input.joinCode,
          assignment.arm,
          assignment.blockIndex,
          input.consentVersion,
          input.consentedAt,
          input.extensionVersion,
          input.currentStepId,
          input.createdAt,
        );

      linkAssignment(this.db, assignment.position, input.id);

      this.db.exec('COMMIT');
    } catch (error) {
      this.db.exec('ROLLBACK');
      throw error;
    }

    const created = this.getParticipantById(input.id);
    if (!created) throw new Error('Participant vanished immediately after insert');
    return created;
  }

  getParticipantById(id: string): ParticipantRecord | null {
    const row = this.db.prepare('SELECT * FROM participants WHERE id = ?').get(id) as Row | undefined;
    return row ? toParticipant(row) : null;
  }

  getParticipantByTokenHash(tokenHash: string): ParticipantRecord | null {
    const row = this.db.prepare('SELECT * FROM participants WHERE token_hash = ?').get(tokenHash) as
      | Row
      | undefined;
    return row ? toParticipant(row) : null;
  }

  joinCodeExists(joinCode: string): boolean {
    const row = this.db.prepare('SELECT 1 AS hit FROM participants WHERE join_code = ?').get(joinCode);
    return row !== undefined;
  }

  setCurrentStep(participantId: string, stepId: string): void {
    this.db.prepare('UPDATE participants SET current_step_id = ? WHERE id = ?').run(stepId, participantId);
  }

  claimGiftLink(participantId: string, now: number): string | null {
    const existing = this.getGiftLinkForParticipant(participantId);
    if (existing) return existing;

    this.db.exec('BEGIN IMMEDIATE');
    try {
      const row = this.db
        .prepare(
          `SELECT id, url FROM gift_links
            WHERE assigned_participant_id IS NULL
            ORDER BY id LIMIT 1`,
        )
        .get() as Row | undefined;

      if (!row) {
        this.db.exec('ROLLBACK');
        return null;
      }

      const id = num(row, 'id');
      this.db
        .prepare('UPDATE gift_links SET assigned_participant_id = ?, assigned_at = ? WHERE id = ?')
        .run(participantId, now, id);
      this.db.prepare('UPDATE participants SET gift_link_id = ? WHERE id = ?').run(id, participantId);
      this.db.exec('COMMIT');
      return str(row, 'url');
    } catch (error) {
      this.db.exec('ROLLBACK');
      throw error;
    }
  }

  getGiftLinkForParticipant(participantId: string): string | null {
    const row = this.db
      .prepare('SELECT url FROM gift_links WHERE assigned_participant_id = ?')
      .get(participantId) as Row | undefined;
    return row ? str(row, 'url') : null;
  }

  addGiftLinks(urls: readonly string[], now: number): { added: number; duplicates: number } {
    const insert = this.db.prepare(
      'INSERT OR IGNORE INTO gift_links (url, assigned_participant_id, assigned_at, created_at) VALUES (?, NULL, NULL, ?)',
    );
    let added = 0;
    this.db.exec('BEGIN IMMEDIATE');
    try {
      for (const url of urls) {
        const result = insert.run(url, now);
        if (result.changes > 0) added += 1;
      }
      this.db.exec('COMMIT');
    } catch (error) {
      this.db.exec('ROLLBACK');
      throw error;
    }
    return { added, duplicates: urls.length - added };
  }

  countUnassignedGiftLinks(): number {
    const row = this.db
      .prepare('SELECT COUNT(*) AS n FROM gift_links WHERE assigned_participant_id IS NULL')
      .get() as Row;
    return num(row, 'n');
  }

  insertUsageEvents(participantId: string, events: readonly UsageEvent[], now: number): number {
    const insert = this.db.prepare(
      `INSERT OR IGNORE INTO usage_events
         (participant_id, event_id, platform, ts, label, confidence, prompt_chars,
          prompt_tokens_approx, window_size, session_id, classifier_version,
          contract_version, taxonomy_version, received_at)
       VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)`,
    );

    let accepted = 0;
    this.db.exec('BEGIN IMMEDIATE');
    try {
      for (const event of events) {
        const result = insert.run(
          participantId,
          event.eventId,
          event.platform,
          event.ts,
          event.label,
          event.confidence,
          event.promptChars,
          event.promptTokensApprox,
          event.windowSize,
          event.sessionId,
          event.classifierVersion,
          event.contractVersion,
          event.taxonomyVersion,
          now,
        );
        if (result.changes > 0) accepted += 1;
      }
      this.db.exec('COMMIT');
    } catch (error) {
      this.db.exec('ROLLBACK');
      throw error;
    }
    return accepted;
  }

  upsertStatuses(participantId: string, updates: readonly StatusUpdate[], now: number): number {
    const upsert = this.db.prepare(
      `INSERT INTO status_flags (participant_id, key, value, ts, export_metadata, observed_item_count, received_at)
       VALUES (?, ?, ?, ?, ?, ?, ?)
       ON CONFLICT (participant_id, key) DO UPDATE SET
         value = excluded.value,
         ts = excluded.ts,
         export_metadata = COALESCE(excluded.export_metadata, status_flags.export_metadata),
         observed_item_count = COALESCE(excluded.observed_item_count, status_flags.observed_item_count),
         received_at = excluded.received_at`,
    );

    this.db.exec('BEGIN IMMEDIATE');
    try {
      for (const update of updates) {
        // Re-validate the metadata here, at the write boundary, rather than
        // trusting that the route already did. This is the last point before
        // anything reaches disk.
        const metadata = update.exportMetadata
          ? JSON.stringify(exportMetadataSchema.parse(update.exportMetadata))
          : null;
        upsert.run(
          participantId,
          update.key,
          update.value ? 1 : 0,
          update.ts,
          metadata,
          update.observedItemCount ?? null,
          now,
        );
      }
      this.db.exec('COMMIT');
    } catch (error) {
      this.db.exec('ROLLBACK');
      throw error;
    }
    return updates.length;
  }

  insertErrors(participantId: string, errors: readonly ErrorReport[], now: number): number {
    const insert = this.db.prepare(
      `INSERT INTO errors (participant_id, step, code, selector_key, platform, ts, detail, received_at)
       VALUES (?, ?, ?, ?, ?, ?, ?, ?)`,
    );
    this.db.exec('BEGIN IMMEDIATE');
    try {
      for (const report of errors) {
        insert.run(
          participantId,
          report.step,
          report.code,
          report.selectorKey ?? null,
          report.platform ?? null,
          report.ts,
          report.detail ?? null,
          now,
        );
      }
      this.db.exec('COMMIT');
    } catch (error) {
      this.db.exec('ROLLBACK');
      throw error;
    }
    return errors.length;
  }

  recordStepCompletion(participantId: string, stepId: string, ts: number, success: boolean): void {
    this.db
      .prepare(
        `INSERT INTO step_completions (participant_id, step_id, ts, success)
         VALUES (?, ?, ?, ?)
         ON CONFLICT (participant_id, step_id) DO UPDATE SET ts = excluded.ts, success = excluded.success`,
      )
      .run(participantId, stepId, ts, success ? 1 : 0);
  }

  withdraw(participantId: string, ts: number, initiatedBy: string, backupCount: number): WithdrawalResult {
    this.db.exec('BEGIN IMMEDIATE');
    try {
      // Release the gift link back to the pool rather than burning it.
      this.db
        .prepare(
          'UPDATE gift_links SET assigned_participant_id = NULL, assigned_at = NULL WHERE assigned_participant_id = ?',
        )
        .run(participantId);

      this.db.prepare('DELETE FROM usage_events WHERE participant_id = ?').run(participantId);
      this.db.prepare('DELETE FROM status_flags WHERE participant_id = ?').run(participantId);
      this.db.prepare('DELETE FROM errors WHERE participant_id = ?').run(participantId);
      this.db.prepare('DELETE FROM step_completions WHERE participant_id = ?').run(participantId);
      this.db
        .prepare('UPDATE assignment_queue SET participant_id = NULL WHERE participant_id = ?')
        .run(participantId);
      this.db.prepare('DELETE FROM participants WHERE id = ?').run(participantId);

      this.db
        .prepare(
          `INSERT INTO withdrawals (participant_id, ts, initiated_by, pending_backup_purge, purged_backups_at)
           VALUES (?, ?, ?, ?, NULL)
           ON CONFLICT (participant_id) DO UPDATE SET
             ts = excluded.ts,
             initiated_by = excluded.initiated_by,
             pending_backup_purge = excluded.pending_backup_purge`,
        )
        .run(participantId, ts, initiatedBy, backupCount);

      this.db.exec('COMMIT');
    } catch (error) {
      this.db.exec('ROLLBACK');
      throw error;
    }

    return { purged: true, pendingBackupPurge: backupCount };
  }

  listPendingBackupPurges(): Array<{ participantId: string; pendingBackupPurge: number }> {
    const rows = this.db
      .prepare('SELECT participant_id, pending_backup_purge FROM withdrawals WHERE purged_backups_at IS NULL')
      .all() as Row[];
    return rows.map((row) => ({
      participantId: str(row, 'participant_id'),
      pendingBackupPurge: num(row, 'pending_backup_purge'),
    }));
  }

  markBackupsPurged(participantId: string, ts: number): void {
    this.db
      .prepare('UPDATE withdrawals SET pending_backup_purge = 0, purged_backups_at = ? WHERE participant_id = ?')
      .run(ts, participantId);
  }

  listAssignments(): AssignmentRow[] {
    const rows = this.db
      .prepare(
        `SELECT p.id, p.join_code, p.arm, p.created_at, p.withdrawn_at, g.url AS gift_link
           FROM participants p
           LEFT JOIN gift_links g ON g.assigned_participant_id = p.id
          ORDER BY p.created_at`,
      )
      .all() as Row[];
    return rows.map((row) => ({
      participantId: str(row, 'id'),
      joinCode: str(row, 'join_code'),
      arm: str(row, 'arm') as Arm,
      createdAt: num(row, 'created_at'),
      withdrawnAt: maybeNum(row, 'withdrawn_at'),
      giftLink: typeof row['gift_link'] === 'string' ? (row['gift_link'] as string) : null,
    }));
  }

  getExportMetadata(participantId: string): ExportMetadata | null {
    const row = this.db
      .prepare("SELECT export_metadata FROM status_flags WHERE participant_id = ? AND key = 'export_captured'")
      .get(participantId) as Row | undefined;
    const raw = row?.['export_metadata'];
    if (typeof raw !== 'string') return null;
    return exportMetadataSchema.parse(JSON.parse(raw));
  }

  close(): void {
    this.db.close();
  }
}
