/*
 * ============================================================================
 *  RANDOMIZATION — the single authority for arm assignment
 * ============================================================================
 *
 *  Nothing else in the system assigns an arm. Not the extension, not Qualtrics,
 *  not the join code. If you find arm-deciding logic anywhere else, it is a bug.
 *
 *  Blocked randomization: arms are drawn from pre-generated permuted blocks of
 *  `blockSize` (half control, half portability), so the two groups stay balanced
 *  even if recruitment stops early — which it will, because Prolific studies end
 *  when the quota fills, not when the design says so.
 *
 *  The queue is persisted as rows rather than computed on demand so the
 *  realised assignment sequence is auditable after the run.
 */

import { randomInt } from 'node:crypto';
import type { DatabaseSync } from 'node:sqlite';
import type { Arm } from './db/store.ts';

const ARMS: readonly Arm[] = ['control', 'portability'];

/** Unbiased Fisher-Yates using the CSPRNG. */
function shuffle<T>(items: T[]): T[] {
  for (let i = items.length - 1; i > 0; i -= 1) {
    const j = randomInt(0, i + 1);
    const a = items[i] as T;
    const b = items[j] as T;
    items[i] = b;
    items[j] = a;
  }
  return items;
}

export function makeBlock(blockSize: number): Arm[] {
  if (blockSize % ARMS.length !== 0) {
    throw new Error(`blockSize (${blockSize}) must be divisible by the number of arms (${ARMS.length})`);
  }
  const perArm = blockSize / ARMS.length;
  const block: Arm[] = [];
  for (const arm of ARMS) {
    for (let i = 0; i < perArm; i += 1) block.push(arm);
  }
  return shuffle(block);
}

function appendBlock(db: DatabaseSync, blockSize: number): number {
  const row = db.prepare('SELECT COALESCE(MAX(block_index), -1) AS max_index FROM assignment_queue').get() as
    | { max_index: number }
    | undefined;
  const blockIndex = (row?.max_index ?? -1) + 1;

  const insert = db.prepare(
    'INSERT INTO assignment_queue (block_index, arm, participant_id, consumed_at) VALUES (?, ?, NULL, NULL)',
  );
  for (const arm of makeBlock(blockSize)) {
    insert.run(blockIndex, arm);
  }
  return blockIndex;
}

/**
 * Consume the next queue slot. MUST be called inside an open transaction —
 * `SqliteStore.createParticipant` owns that transaction, so a crash between
 * drawing an arm and inserting the participant cannot burn a slot.
 *
 * The slot is marked consumed here but is not linked to the participant yet:
 * the participant row does not exist until the caller inserts it, and
 * assignment_queue.participant_id is a foreign key. The caller closes the loop
 * with `linkAssignment` inside the same transaction.
 */
export function drawNextArm(
  db: DatabaseSync,
  now: number,
  blockSize: number,
): { arm: Arm; blockIndex: number; position: number } {
  let row = db
    .prepare(
      'SELECT position, block_index, arm FROM assignment_queue WHERE consumed_at IS NULL ORDER BY position LIMIT 1',
    )
    .get() as { position: number; block_index: number; arm: Arm } | undefined;

  if (!row) {
    appendBlock(db, blockSize);
    row = db
      .prepare(
        'SELECT position, block_index, arm FROM assignment_queue WHERE consumed_at IS NULL ORDER BY position LIMIT 1',
      )
      .get() as { position: number; block_index: number; arm: Arm } | undefined;
  }

  if (!row) throw new Error('Randomization queue is empty immediately after being refilled');

  db.prepare('UPDATE assignment_queue SET consumed_at = ? WHERE position = ?').run(now, row.position);

  return { arm: row.arm, blockIndex: row.block_index, position: row.position };
}

/** Links a consumed slot to its participant, once that row exists. Same transaction as drawNextArm. */
export function linkAssignment(db: DatabaseSync, position: number, participantId: string): void {
  db.prepare('UPDATE assignment_queue SET participant_id = ? WHERE position = ?').run(participantId, position);
}
