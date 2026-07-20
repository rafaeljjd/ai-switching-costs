/*
 * ============================================================================
 *  HOT-UPDATABLE CONFIG — selectors and runtime parameters
 * ============================================================================
 *
 *  ChatGPT and Claude will both change their DOM during the study. Every
 *  selector the extension uses lives here and is served by the backend, so
 *  drift is fixed by editing one JSON file on the server — no Chrome Web Store
 *  re-release, no waiting for review, no participants silently logging nothing.
 *
 *  Each selector key maps to an ORDERED FALLBACK CHAIN. The extension tries
 *  each in turn and uses the first that matches. A full miss emits a
 *  `selector_miss` error naming the key, so the team can see exactly which
 *  selector broke, for which participant, on which platform.
 *
 *  docs/SELECTORS.md is generated from SELECTOR_KEYS below.
 */

import { z } from 'zod';
import { DEFAULT_LABEL_WINDOW } from './classifier-contract.js';
import { PLATFORMS } from './telemetry.js';

/* -------------------------------------------------------------------------- */
/* Selector keys                                                               */
/* -------------------------------------------------------------------------- */

/**
 * Claude selectors. Claude may be automated (import flow), so this set covers
 * both observation and interaction.
 */
export const CLAUDE_SELECTOR_KEYS = {
  /** The prompt composer (contenteditable / ProseMirror root). */
  composer: 'Prompt composer element; read at submit to measure length.',
  /** Send button, used to detect submission by click. */
  submitButton: 'Send button; click target observed to detect submission.',
  /** Container that holds the message thread; used for the observer fallback. */
  conversationRoot: 'Message thread container; MutationObserver root.',
  /** A rendered user message bubble; the fallback submission signal. */
  userMessage: 'Rendered user message; appearance is the fallback submit signal.',
  /** Any element present only when authenticated. Drives redemption detection. */
  loggedInMarker: 'Present only when a Claude session is authenticated.',
  /** Any element present only when logged out. */
  loggedOutMarker: 'Present only when logged out (login/signup CTA).',
  /** Indicator that the account is on a paid plan (post-redemption). */
  paidPlanMarker: 'Indicates an active paid plan; confirms gift redemption.',
  /** Entry point to settings, for the import flow. */
  settingsEntry: 'Opens settings; first step of the memory-import flow.',
  /** The memory/personalization settings section. */
  memorySection: 'Memory / personalization settings section.',
  /** The control that opens the memory-import UI. */
  memoryImportEntry: 'Opens the memory-import control.',
  /** The field the export text is submitted through. */
  memoryImportInput: 'Input the memory export text is submitted through.',
  /** Confirm/submit control for the import. */
  memoryImportSubmit: 'Confirms the memory import.',
  /** Success indicator after import. Read silently; never surfaced. */
  memoryImportSuccess: 'Import success indicator. Read silently, never shown to the participant.',
  /** Rendered memory items, for endline verification counts. */
  memoryItems: 'Rendered memory entries; counted for endline verification.',
} as const;

/**
 * ChatGPT selectors. OBSERVATION ONLY. Nothing in this set may be used to
 * click, type, submit, or otherwise act on the participant's behalf — see the
 * no-automation constraint. `composer` here is read at submit to measure
 * length; it is never written to.
 */
export const CHATGPT_SELECTOR_KEYS = {
  composer: 'Prompt composer; READ ONLY, to measure length at submit.',
  submitButton: 'Send button; observed for clicks. Never clicked by us.',
  conversationRoot: 'Message thread container; MutationObserver root.',
  userMessage: 'Rendered user message; fallback submit signal.',
  loggedInMarker: 'Present only when a ChatGPT session is authenticated.',
  /** Deletion-compliance observation only; the participant does the deleting. */
  settingsEntry: 'Settings entry point; used to GUIDE the participant, never clicked by us.',
  memorySettings: 'Memory settings panel; observed to record before/after state.',
  memoryItems: 'Rendered memory entries; counted for deletion before/after.',
  memoryEmptyState: 'Empty-state marker confirming memory is cleared.',
  historyList: 'Chat history list; counted for deletion before/after.',
  historyEmptyState: 'Empty-state marker confirming history is cleared.',
} as const;

export type ClaudeSelectorKey = keyof typeof CLAUDE_SELECTOR_KEYS;
export type ChatGptSelectorKey = keyof typeof CHATGPT_SELECTOR_KEYS;

export const SELECTOR_KEYS = {
  claude: CLAUDE_SELECTOR_KEYS,
  chatgpt: CHATGPT_SELECTOR_KEYS,
} as const;

/* -------------------------------------------------------------------------- */
/* Import plans — how the arm reaches the client without being labelled        */
/* -------------------------------------------------------------------------- */

/**
 * Import mechanisms, all implemented behind one interface.
 *  - 'none'     : no import is performed (control).
 *  - 'dom'      : drive Claude's memory-import UI via hot-config selectors.
 *  - 'endpoint' : call a sanctioned Anthropic import endpoint, if one exists.
 *                 OPEN ITEM — confirm with the research team.
 */
export const IMPORT_MECHANISMS = ['none', 'dom', 'endpoint'] as const;
export type ImportMechanism = (typeof IMPORT_MECHANISMS)[number];

/**
 * Plans are referenced by opaque code. EVERY participant's config contains
 * EVERY plan, so the config itself reveals nothing. The participant's own plan
 * code arrives transiently in the step program at execution time and is never
 * persisted. See docs/BLINDING.md for the residual-leakage analysis: this
 * minimises, but cannot fully eliminate, inference by a participant who
 * instruments the running extension.
 */
export const planSchema = z
  .object({
    importMechanism: z.enum(IMPORT_MECHANISMS),
  })
  .strict();

export type Plan = z.infer<typeof planSchema>;

/* -------------------------------------------------------------------------- */
/* Config schema                                                               */
/* -------------------------------------------------------------------------- */

const selectorChain = z.array(z.string().min(1)).min(1);

const claudeSelectorsSchema = z
  .object(
    Object.fromEntries(
      Object.keys(CLAUDE_SELECTOR_KEYS).map((key) => [key, selectorChain]),
    ) as Record<ClaudeSelectorKey, typeof selectorChain>,
  )
  .strict();

const chatgptSelectorsSchema = z
  .object(
    Object.fromEntries(
      Object.keys(CHATGPT_SELECTOR_KEYS).map((key) => [key, selectorChain]),
    ) as Record<ChatGptSelectorKey, typeof selectorChain>,
  )
  .strict();

export const remoteConfigSchema = z
  .object({
    /** Monotonic. The extension only adopts a config with a higher version. */
    version: z.number().int().positive(),
    updatedAt: z.number().int().nonnegative(),
    params: z
      .object({
        /** N: how many previous LABELS (never text) go into the classifier context. */
        labelWindowSize: z.number().int().min(0).max(10),
        /** Below this confidence the reserved `uncertain` label is recorded instead. */
        confidenceFloor: z.number().min(0).max(1),
        /** Idle gap after which the rolling window resets. */
        idleResetMs: z.number().int().positive(),
        /** Telemetry flush cadence. */
        syncIntervalMs: z.number().int().positive(),
        syncBatchMax: z.number().int().positive().max(500),
        /** How often the extension re-fetches this config. */
        configRefreshMs: z.number().int().positive(),
        /**
         * D: the fixed duration of the "Configuring your setup…" phase.
         * IDENTICAL FOR EVERY PARTICIPANT. The phase ends at exactly D whether
         * or not any underlying work finished. Changing this per-arm would
         * break blinding, which is why it lives in params and not in a plan.
         */
        configuringPhaseMs: z.number().int().positive(),
        /** Hard ceiling on a single import attempt; always < configuringPhaseMs. */
        importTimeoutMs: z.number().int().positive(),
        classifierImpl: z.enum(['placeholder', 'onnx']),
        /** Path, relative to the extension root, of the ONNX model directory. */
        modelAssetPath: z.string().min(1),
        /** Kill switch: content scripts go inert when false. */
        loggingEnabled: z.boolean(),
      })
      .strict(),
    plans: z.record(z.string().min(1), planSchema),
    selectors: z
      .object({
        claude: claudeSelectorsSchema,
        chatgpt: chatgptSelectorsSchema,
      })
      .strict(),
  })
  .strict();

export type RemoteConfig = z.infer<typeof remoteConfigSchema>;
export type PlatformSelectorKey = ClaudeSelectorKey | ChatGptSelectorKey;

/* -------------------------------------------------------------------------- */
/* Bundled fallback                                                            */
/* -------------------------------------------------------------------------- */

/**
 * Shipped with the extension and used until the first successful config fetch
 * (and if the backend is unreachable). Selectors here are best-effort starting
 * points recorded on the date below; the SERVED config is the source of truth
 * during the run.
 *
 * Verified against: claude.ai and chatgpt.com, 2026-07-20.
 * Re-verify before launch — see docs/SELECTORS.md.
 */
export const FALLBACK_CONFIG: RemoteConfig = {
  version: 1,
  updatedAt: 0,
  params: {
    labelWindowSize: DEFAULT_LABEL_WINDOW,
    confidenceFloor: 0.5,
    idleResetMs: 30 * 60 * 1000,
    syncIntervalMs: 5 * 60 * 1000,
    syncBatchMax: 200,
    configRefreshMs: 6 * 60 * 60 * 1000,
    configuringPhaseMs: 25_000,
    importTimeoutMs: 20_000,
    classifierImpl: 'placeholder',
    modelAssetPath: 'models/task-classifier',
    loggingEnabled: true,
  },
  plans: {
    // Both plans are present in EVERY participant's config, so the config file
    // itself reveals nothing about the reader. The codes are deliberately
    // opaque rather than "control"/"treatment"; the mapping is documented
    // server-side only, in backend/README.md.
    pl_7f2ac1: { importMechanism: 'none' },
    pl_9d3b8e: { importMechanism: 'dom' },
  },
  selectors: {
    claude: {
      composer: ['div.ProseMirror[contenteditable="true"]', 'div[contenteditable="true"]'],
      submitButton: ['button[aria-label="Send message"]', 'button[aria-label*="Send" i]'],
      conversationRoot: ['div[data-test-render-count]', 'main'],
      userMessage: ['div[data-testid="user-message"]', 'div[data-test-render-count] .font-user-message'],
      loggedInMarker: ['button[data-testid="user-menu-button"]', 'nav[aria-label="Sidebar"]'],
      loggedOutMarker: ['a[href*="/login"]', 'button[data-testid="login-button"]'],
      paidPlanMarker: ['[data-testid="plan-badge"]', '[data-testid="user-menu-button"] [class*="badge"]'],
      settingsEntry: ['a[href="/settings/profile"]', 'button[data-testid="settings-button"]'],
      memorySection: ['a[href*="/settings/data-privacy-controls"]', 'section[data-testid="memory-settings"]'],
      memoryImportEntry: ['button[data-testid="import-memory"]', 'button[aria-label*="import" i]'],
      memoryImportInput: ['textarea[data-testid="memory-import-input"]', 'div[role="dialog"] textarea'],
      memoryImportSubmit: ['button[data-testid="memory-import-submit"]', 'div[role="dialog"] button[type="submit"]'],
      memoryImportSuccess: ['[data-testid="memory-import-success"]', '[role="status"]'],
      memoryItems: ['[data-testid="memory-item"]', 'li[data-memory-id]'],
    },
    chatgpt: {
      composer: ['div#prompt-textarea[contenteditable="true"]', 'textarea#prompt-textarea'],
      submitButton: ['button[data-testid="send-button"]', 'button[aria-label*="Send" i]'],
      conversationRoot: ['main div.flex.flex-col.text-sm', 'main'],
      userMessage: ['div[data-message-author-role="user"]'],
      loggedInMarker: ['button[data-testid="profile-button"]', 'nav[aria-label="Chat history"]'],
      settingsEntry: ['button[data-testid="settings-button"]'],
      memorySettings: ['div[data-testid="memory-settings"]', 'div[role="dialog"] [id*="memory" i]'],
      memoryItems: ['div[data-testid="memory-item"]', 'div[role="dialog"] table tbody tr'],
      memoryEmptyState: ['[data-testid="memory-empty"]'],
      historyList: ['nav[aria-label="Chat history"] li', 'nav ol li'],
      historyEmptyState: ['[data-testid="history-empty"]'],
    },
  },
};

export const PLATFORM_LIST = PLATFORMS;
