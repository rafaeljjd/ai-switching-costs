/*
 * ============================================================================
 *  TELEMETRY SYNC — batched, queued offline, retried with backoff
 * ============================================================================
 *
 *  Labels and status/error records accumulate in chrome.storage and flush on a
 *  schedule. The queue is typed as the strict telemetry types, so "there is no
 *  raw text to sync" is enforced by the type system, not by remembering — and
 *  every batch is re-validated by validateTelemetryBatch inside the API client
 *  immediately before it hits the wire.
 *
 *  Backoff exists because a participant's laptop is offline more than a
 *  server is, and losing a week of labels to a transient outage would be a
 *  real data loss. Successful sends clear only what was actually accepted.
 */

import type { StoredState } from './state.ts';
import { getState, updateState } from './state.ts';
import { sendTelemetry, ApiError } from './api-client.ts';

const EXTENSION_VERSION = chrome.runtime.getManifest().version;
const MAX_BACKOFF_MS = 60 * 60 * 1000; // an hour

function backoffMs(failures: number): number {
  // 30s, 60s, 120s, ... capped. Jitter avoids a thundering herd if the backend
  // restarts and every extension retries on the same tick.
  const base = Math.min(MAX_BACKOFF_MS, 30_000 * 2 ** Math.max(0, failures - 1));
  return base + Math.floor(Math.random() * 5_000);
}

export async function flush(now: number): Promise<void> {
  const state = await getState();

  if (state.withdrawn || !state.token) return;
  if (now < state.nextSyncAttemptAt) return;

  const batchMax = state.config?.params.syncBatchMax ?? 200;
  const events = state.queue.events.slice(0, batchMax);
  const statuses = state.queue.statuses.slice(0, 100);
  const errors = state.queue.errors.slice(0, 100);

  if (events.length === 0 && statuses.length === 0 && errors.length === 0) return;

  try {
    await sendTelemetry(state.token, {
      sentAt: now,
      extensionVersion: EXTENSION_VERSION,
      events,
      statuses,
      errors,
    });

    // Drop exactly what we sent. Anything queued while the request was in
    // flight stays, and goes next time.
    await updateState((draft) => {
      draft.queue.events.splice(0, events.length);
      draft.queue.statuses.splice(0, statuses.length);
      draft.queue.errors.splice(0, errors.length);
      draft.syncFailureCount = 0;
      draft.nextSyncAttemptAt = 0;
    });
  } catch (error) {
    if (error instanceof ApiError && error.status === 410) {
      // Server says this participant has withdrawn. Stop trying and go inert.
      await updateState((draft) => {
        draft.withdrawn = true;
        draft.queue = { events: [], statuses: [], errors: [] };
      });
      return;
    }

    await updateState((draft) => {
      draft.syncFailureCount += 1;
      draft.nextSyncAttemptAt = now + backoffMs(draft.syncFailureCount);
    });
  }
}

/** Cap the queue so an offline participant cannot grow storage without bound. */
export function trimQueue(state: StoredState): void {
  const CAP = 5_000;
  if (state.queue.events.length > CAP) {
    // Keep the most recent. Older labels are the ones we can most afford to
    // lose if a device is offline for weeks.
    state.queue.events.splice(0, state.queue.events.length - CAP);
  }
}
