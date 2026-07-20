/*
 * ============================================================================
 *  PER-PROMPT LOGGING PIPELINE — the scientific payload
 * ============================================================================
 *
 *  A prompt arrives (from either platform's content script), gets classified,
 *  and becomes one UsageEvent. The prompt TEXT lives only inside this function:
 *  it is measured, sent to the classifier, turned into a label, and its
 *  reference is dropped. It is never stored and never queued.
 *
 *  The rolling label window lives in service-worker memory (this module),
 *  keyed by platform+conversation. It holds LABELS, never text. It resets on
 *  idle timeout or conversation change, which is all "session boundary" needs
 *  to mean for disambiguation.
 */

import {
  CONTRACT_VERSION,
  makeUsageEvent,
  normalizePromptText,
  TAXONOMY_VERSION,
  type Platform,
  type TaskLabel,
  type UsageEvent,
} from '@switching-costs/shared';
import { newEventId, newSessionId } from '../common/ids.ts';
import type { ClassifierHandle } from './classifier-host.ts';

interface WindowState {
  sessionId: string;
  conversationKey: string;
  labels: TaskLabel[];
  lastActivityAt: number;
}

/** In-memory only. Lost on service-worker eviction, which is fine: the window is a disambiguation aid, not data. */
const windows = new Map<Platform, WindowState>();

function sessionKey(platform: Platform): Platform {
  return platform;
}

/**
 * Return the rolling window for this prompt, resetting it if the conversation
 * changed or the participant was idle past the configured gap.
 */
function windowFor(
  platform: Platform,
  conversationKey: string,
  now: number,
  idleResetMs: number,
): WindowState {
  const existing = windows.get(sessionKey(platform));

  const changedConversation = existing && existing.conversationKey !== conversationKey;
  const wentIdle = existing && now - existing.lastActivityAt > idleResetMs;

  if (!existing || changedConversation || wentIdle) {
    const fresh: WindowState = {
      sessionId: newSessionId(),
      conversationKey,
      labels: [],
      lastActivityAt: now,
    };
    windows.set(sessionKey(platform), fresh);
    return fresh;
  }

  existing.lastActivityAt = now;
  return existing;
}

export interface LogPromptInput {
  platform: Platform;
  /** EPHEMERAL. Measured, classified, dropped. */
  text: string;
  conversationKey: string;
  ts: number;
  windowSize: number;
  confidenceFloor: number;
  idleResetMs: number;
}

/**
 * Classify one prompt and return the event to queue. Returns null if the text
 * was empty (nothing to log).
 */
export async function logPrompt(
  input: LogPromptInput,
  classifier: ClassifierHandle,
): Promise<UsageEvent | null> {
  // Measure length from the normalised text, matching what the classifier
  // sees, so promptChars corresponds to the classified input.
  const promptChars = normalizePromptText(input.text).length;
  if (promptChars === 0) return null;

  const state = windowFor(input.platform, input.conversationKey, input.ts, input.idleResetMs);

  // The window passed in is a COPY of labels only — the classifier never sees
  // prior text because none is kept.
  const result = await classifier.classify({
    text: input.text,
    labelWindow: [...state.labels],
    windowSize: input.windowSize,
    confidenceFloor: input.confidenceFloor,
  });

  // Advance the rolling window with the new LABEL. `uncertain`/`classifier_error`
  // are kept in the window verbatim — they are legitimate context, and the
  // training format includes them.
  state.labels.push(result.label);
  if (state.labels.length > input.windowSize) {
    state.labels.splice(0, state.labels.length - input.windowSize);
  }

  const event = makeUsageEvent({
    eventId: newEventId(),
    platform: input.platform,
    ts: input.ts,
    label: result.label,
    confidence: result.confidence,
    promptChars,
    windowSize: input.windowSize,
    sessionId: state.sessionId,
    classifierVersion: result.classifierVersion,
    contractVersion: CONTRACT_VERSION,
    taxonomyVersion: TAXONOMY_VERSION,
  });

  // input.text goes out of scope on return. Nothing retains it.
  return event;
}

/** Drop all rolling windows. Used on withdrawal so nothing lingers in memory. */
export function resetWindows(): void {
  windows.clear();
}
