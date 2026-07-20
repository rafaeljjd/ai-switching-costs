/*
 * Message contract between content scripts, the service worker, and the
 * offscreen classifier host.
 *
 * `PROMPT_SUBMITTED.text` is the only field in this file that carries
 * participant content. It travels content script -> service worker -> offscreen
 * -> worker, is turned into a label, and the reference is dropped. It is never
 * written to chrome.storage, never put in a telemetry payload, and never
 * logged. Every hop that handles it says so at the point where it does.
 */

import type { ExportMetadata, Platform, RemoteConfig, TaskLabel } from '@switching-costs/shared';

/* -- content script -> service worker -------------------------------------- */

export interface PromptSubmittedMessage {
  type: 'PROMPT_SUBMITTED';
  platform: Platform;
  /** EPHEMERAL. Classified, then dropped. Never persisted anywhere. */
  text: string;
  /** Conversation identity (URL path). Changing it resets the rolling window. */
  conversationKey: string;
  ts: number;
}

export interface PageStateMessage {
  type: 'PAGE_STATE';
  platform: Platform;
  loggedIn?: boolean;
  paidPlan?: boolean;
  /** Memory entries visible on screen, for deletion/verification steps. A count, not content. */
  memoryItemCount?: number;
  historyItemCount?: number;
  ts: number;
}

export interface SelectorMissMessage {
  type: 'SELECTOR_MISS';
  platform: Platform;
  selectorKey: string;
  ts: number;
}

export interface GetConfigMessage {
  type: 'GET_CONFIG';
}

/* -- service worker -> content script -------------------------------------- */

export interface ConfigUpdatedMessage {
  type: 'CONFIG_UPDATED';
  config: RemoteConfig;
  /** False when the participant has withdrawn or logging is disabled. Content scripts go inert. */
  enabled: boolean;
}

/* -- onboarding/popup UI <-> service worker -------------------------------- */

export interface GetUiStateMessage {
  type: 'GET_UI_STATE';
}

export interface ConsentMessage {
  type: 'RECORD_CONSENT';
  consentVersion: string;
  ts: number;
}

/**
 * The participant's pasted memory export.
 *
 * The text is parsed into counts in the service worker and then dropped. For a
 * participant whose program calls for an import, it is handed to the import
 * mechanism inside the same turn and released immediately afterwards. It is
 * never stored.
 */
export interface SubmitExportMessage {
  type: 'SUBMIT_EXPORT';
  text: string;
  ts: number;
}

export interface StartConfigureMessage {
  type: 'START_CONFIGURE';
}

export interface CompleteStepMessage {
  type: 'COMPLETE_STEP';
  stepId: string;
  success: boolean;
}

export interface WithdrawMessage {
  type: 'WITHDRAW';
}

export interface OpenOnboardingMessage {
  type: 'OPEN_ONBOARDING';
}

/* -- service worker <-> offscreen ------------------------------------------ */

export interface ClassifyRequestMessage {
  type: 'CLASSIFY';
  requestId: string;
  /** EPHEMERAL. */
  text: string;
  /** LABELS ONLY — never the text of previous prompts. */
  labelWindow: TaskLabel[];
  windowSize: number;
  confidenceFloor: number;
}

export interface ClassifyResponse {
  requestId: string;
  label: TaskLabel;
  confidence: number;
  classifierVersion: string;
}

export interface ConfigureClassifierMessage {
  type: 'CONFIGURE_CLASSIFIER';
  impl: 'placeholder' | 'onnx';
  modelAssetPath: string;
}

/* -- UI state -------------------------------------------------------------- */

export interface UiState {
  consentRecorded: boolean;
  enrolled: boolean;
  joinCode: string | null;
  giftLink: string | null;
  currentStepId: string | null;
  /** Fixed-duration blinded phase; both fields identical across arms. */
  configurePhase: { startedAt: number; durationMs: number } | null;
  redemptionComplete: boolean;
  exportMetadata: ExportMetadata | null;
  deletionBefore: number | null;
  deletionAfter: number | null;
  endlineDone: boolean;
  withdrawn: boolean;
  /** Set when the last backend call failed; the UI shows a neutral retry, never an arm-specific message. */
  lastErrorStep: string | null;
}

export type ExtensionMessage =
  | PromptSubmittedMessage
  | PageStateMessage
  | SelectorMissMessage
  | GetConfigMessage
  | GetUiStateMessage
  | ConsentMessage
  | SubmitExportMessage
  | StartConfigureMessage
  | CompleteStepMessage
  | WithdrawMessage
  | OpenOnboardingMessage;
