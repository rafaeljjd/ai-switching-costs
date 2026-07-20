/*
 * Repository interface.
 *
 * Everything above this line in the call graph talks to `Store`, never to
 * SQLite directly. Swapping to Postgres for the main wave means writing one
 * more implementation of this interface — no route handler changes. (SQLite in
 * WAL mode will plausibly carry the whole study at this write volume; the
 * interface exists so that "plausibly" is not a bet we cannot unwind.)
 */

import type { ErrorReport, ExportMetadata, StatusUpdate, UsageEvent } from '@switching-costs/shared';

/**
 * Arm names are SERVER-ONLY. This type deliberately lives in the backend and
 * not in @switching-costs/shared, so the strings "control" and "portability"
 * never appear anywhere in the extension bundle.
 */
export type Arm = 'control' | 'portability';

export interface ParticipantRecord {
  id: string;
  tokenHash: string;
  joinCode: string;
  arm: Arm;
  blockIndex: number;
  giftLinkId: number | null;
  consentVersion: string;
  consentedAt: number;
  extensionVersion: string;
  currentStepId: string;
  createdAt: number;
  withdrawnAt: number | null;
}

export interface CreateParticipantInput {
  id: string;
  tokenHash: string;
  joinCode: string;
  consentVersion: string;
  consentedAt: number;
  extensionVersion: string;
  currentStepId: string;
  createdAt: number;
}

export interface AssignmentRow {
  participantId: string;
  joinCode: string;
  arm: Arm;
  createdAt: number;
  withdrawnAt: number | null;
  giftLink: string | null;
}

export interface WithdrawalResult {
  purged: boolean;
  pendingBackupPurge: number;
}

export interface Store {
  /** Create the participant, drawing the next arm from the randomization queue. */
  createParticipant(input: CreateParticipantInput): ParticipantRecord;

  getParticipantById(id: string): ParticipantRecord | null;
  getParticipantByTokenHash(tokenHash: string): ParticipantRecord | null;
  joinCodeExists(joinCode: string): boolean;

  setCurrentStep(participantId: string, stepId: string): void;

  /** Atomically claim an unassigned gift link. Returns null when the pool is empty. */
  claimGiftLink(participantId: string, now: number): string | null;
  getGiftLinkForParticipant(participantId: string): string | null;
  addGiftLinks(urls: readonly string[], now: number): { added: number; duplicates: number };
  countUnassignedGiftLinks(): number;

  /** Idempotent on (participantId, eventId): retried batches do not double-count. */
  insertUsageEvents(participantId: string, events: readonly UsageEvent[], now: number): number;
  upsertStatuses(participantId: string, updates: readonly StatusUpdate[], now: number): number;
  insertErrors(participantId: string, errors: readonly ErrorReport[], now: number): number;
  recordStepCompletion(participantId: string, stepId: string, ts: number, success: boolean): void;

  /** Hard-deletes every row for the participant and writes a withdrawal tombstone. */
  withdraw(participantId: string, ts: number, initiatedBy: string, backupCount: number): WithdrawalResult;
  listPendingBackupPurges(): Array<{ participantId: string; pendingBackupPurge: number }>;
  markBackupsPurged(participantId: string, ts: number): void;

  listAssignments(): AssignmentRow[];
  getExportMetadata(participantId: string): ExportMetadata | null;

  close(): void;
}
