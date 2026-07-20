/*
 * ============================================================================
 *  PERSISTED STATE — chrome.storage.local
 * ============================================================================
 *
 *  Two things are deliberately absent from this shape:
 *
 *  1. Any text field. No prompt text, no export text, no free-form notes.
 *     There is nowhere in `StoredState` to put them, which is the point.
 *
 *  2. The arm. chrome.storage is readable by anyone who opens devtools, so a
 *     stored `arm` would be a client-readable arm value. The extension never
 *     learns its arm; it executes a step program issued by the server. The
 *     plan code on the configure step is used within a single turn and never
 *     written here.
 */

import type { ErrorReport, ExportMetadata, RemoteConfig, StatusUpdate, UsageEvent } from '@switching-costs/shared';

export interface StoredState {
  consentRecorded: boolean;
  consentVersion: string | null;
  consentedAt: number | null;

  participantId: string | null;
  token: string | null;
  joinCode: string | null;
  giftLink: string | null;

  currentStepId: string | null;
  /**
   * Transient carrier for the configure step's plan code + duration, read from
   * the step program and consumed by the configure handler. It holds an opaque
   * plan code for at most the length of one configure run and is cleared
   * afterwards. It is intentionally the one place a plan code touches storage,
   * and only fleetingly — never an arm name, never persisted across the phase.
   */
  _pendingConfigure: { plan: string; durationMs: number } | null;
  /** Fixed-duration blinded phase. Identical fields for every participant. */
  configurePhase: { startedAt: number; durationMs: number } | null;
  /** Tab opened for the configure phase, closed when the phase ends. Both arms. */
  configureTabId: number | null;

  redemptionComplete: boolean;
  redemptionAt: number | null;

  /** Counts only — see common/export-metadata.ts. */
  exportMetadata: ExportMetadata | null;

  deletionBefore: number | null;
  deletionAfter: number | null;
  endlineDone: boolean;

  withdrawn: boolean;
  lastErrorStep: string | null;

  config: RemoteConfig | null;
  configFetchedAt: number;

  /** Offline queue. Typed as the strict telemetry types, so nothing else fits. */
  queue: {
    events: UsageEvent[];
    statuses: StatusUpdate[];
    errors: ErrorReport[];
  };
  nextSyncAttemptAt: number;
  syncFailureCount: number;
}

const DEFAULT_STATE: StoredState = {
  consentRecorded: false,
  consentVersion: null,
  consentedAt: null,
  participantId: null,
  token: null,
  joinCode: null,
  giftLink: null,
  currentStepId: null,
  _pendingConfigure: null,
  configurePhase: null,
  configureTabId: null,
  redemptionComplete: false,
  redemptionAt: null,
  exportMetadata: null,
  deletionBefore: null,
  deletionAfter: null,
  endlineDone: false,
  withdrawn: false,
  lastErrorStep: null,
  config: null,
  configFetchedAt: 0,
  queue: { events: [], statuses: [], errors: [] },
  nextSyncAttemptAt: 0,
  syncFailureCount: 0,
};

const STORAGE_KEY = 'studyState';

let cache: StoredState | null = null;
let writeChain: Promise<void> = Promise.resolve();

export async function getState(): Promise<StoredState> {
  if (cache) return cache;
  const stored = await chrome.storage.local.get(STORAGE_KEY);
  const value = stored[STORAGE_KEY] as Partial<StoredState> | undefined;
  cache = { ...DEFAULT_STATE, ...(value ?? {}) };
  return cache;
}

/**
 * Serialised read-modify-write. The service worker handles messages
 * concurrently, and two overlapping updates would otherwise drop one of them —
 * which, for the telemetry queue, means silently losing logged prompts.
 */
export async function updateState(mutate: (state: StoredState) => void): Promise<StoredState> {
  const run = writeChain.then(async () => {
    const state = await getState();
    mutate(state);
    cache = state;
    await chrome.storage.local.set({ [STORAGE_KEY]: state });
  });
  writeChain = run.catch(() => undefined);
  await run;
  return cache as StoredState;
}

/** Wipes everything. Used by the withdrawal path. */
export async function clearState(): Promise<void> {
  await writeChain;
  cache = { ...DEFAULT_STATE, withdrawn: true };
  await chrome.storage.local.set({ [STORAGE_KEY]: cache });
}

export function isEnrolled(state: StoredState): boolean {
  return Boolean(state.participantId && state.token);
}
