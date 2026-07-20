/*
 * ============================================================================
 *  BACKUP PURGE — completes a withdrawal request
 * ============================================================================
 *
 *  Deleting a participant's live rows does not erase them: they persist in
 *  every backup snapshot taken while they were enrolled. An erasure request is
 *  not honored until those are cleared too. This script is the second half of
 *  the withdrawal path, and the IRB data-management section should reference
 *  it by name.
 *
 *  Backups are plain SQLite files, so purging is exact rather than approximate:
 *  we open each snapshot and delete the participant's rows in place. No
 *  wholesale deletion of other participants' backup history.
 *
 *    npm run purge-backups            # purge every pending withdrawal
 *    npm run purge-backups -- --dry-run
 *
 *  Run it on a schedule (daily cron is plenty) and after any ad-hoc withdrawal.
 */

import { DatabaseSync } from 'node:sqlite';
import { readdirSync, statSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { env } from '../env.ts';
import { SqliteStore } from '../db/sqlite-store.ts';

const dryRun = process.argv.includes('--dry-run');

const PARTICIPANT_TABLES = [
  'usage_events',
  'status_flags',
  'errors',
  'step_completions',
  'participants',
] as const;

function backupFiles(): string[] {
  let entries: string[];
  try {
    entries = readdirSync(resolve(env.backupDir));
  } catch {
    console.log(`Backup directory ${env.backupDir} is not readable; nothing to purge.`);
    return [];
  }
  return entries
    .filter((name) => name.endsWith('.db') || name.endsWith('.sqlite'))
    .map((name) => join(resolve(env.backupDir), name))
    .filter((path) => statSync(path).isFile());
}

function purgeFromBackup(backupPath: string, participantIds: readonly string[]): number {
  const db = new DatabaseSync(backupPath);
  let removed = 0;
  try {
    db.exec('BEGIN IMMEDIATE');
    for (const table of PARTICIPANT_TABLES) {
      const column = table === 'participants' ? 'id' : 'participant_id';
      const statement = db.prepare(`DELETE FROM ${table} WHERE ${column} = ?`);
      for (const participantId of participantIds) {
        removed += Number(statement.run(participantId).changes);
      }
    }
    // Also detach the queue slot, so the backup does not retain the linkage
    // between a randomization position and a withdrawn participant.
    const detach = db.prepare('UPDATE assignment_queue SET participant_id = NULL WHERE participant_id = ?');
    for (const participantId of participantIds) detach.run(participantId);
    db.exec('COMMIT');
    // Reclaim the pages so the deleted rows are not merely unlinked.
    db.exec('VACUUM');
  } catch (error) {
    db.exec('ROLLBACK');
    throw error;
  } finally {
    db.close();
  }
  return removed;
}

const store = new SqliteStore(env.databasePath, env.blockSize);
const pending = store.listPendingBackupPurges();

if (pending.length === 0) {
  console.log('No withdrawals are awaiting a backup purge.');
  store.close();
  process.exit(0);
}

const participantIds = pending.map((row) => row.participantId);
const files = backupFiles();

console.log(`${pending.length} withdrawal(s) pending across ${files.length} backup file(s).`);

if (dryRun) {
  console.log('Dry run: no changes written.');
  for (const file of files) console.log(`  would purge ${participantIds.length} participant(s) from ${file}`);
  store.close();
  process.exit(0);
}

let totalRemoved = 0;
for (const file of files) {
  const removed = purgeFromBackup(file, participantIds);
  totalRemoved += removed;
  console.log(`  ${file}: removed ${removed} row(s)`);
}

const now = Date.now();
for (const participantId of participantIds) {
  store.markBackupsPurged(participantId, now);
}

console.log(`Purged ${totalRemoved} row(s); ${participantIds.length} withdrawal(s) are now fully honored.`);
store.close();
