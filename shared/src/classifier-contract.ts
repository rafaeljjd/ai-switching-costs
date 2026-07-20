/*
 * ============================================================================
 *  CLASSIFIER INPUT-FORMAT CONTRACT — SINGLE SOURCE OF TRUTH
 * ============================================================================
 *
 *  This file defines the EXACT string handed to the classifier at inference
 *  time. The offline fine-tuning script MUST format its training examples with
 *  the identical function.
 *
 *  Why this file exists and why it is the highest-stakes detail in the build:
 *  if production prepends the rolling label window but training used bare
 *  prompts (or vice versa, or with different separators, or a different
 *  truncation point), field accuracy collapses silently. There is no stored
 *  prompt text in the main wave, so the failure is undetectable after the fact
 *  and unrecoverable — you cannot re-run the classifier on data you did not
 *  keep.
 *
 *  HOW THE TRAINING SCRIPT CONSUMES THIS:
 *      npm run emit:contract
 *  writes shared/dist/classifier-contract.json, which pins the template,
 *  separators, truncation limits, tokenizer settings, label list, and a set of
 *  golden examples. The training script reads that file and reimplements
 *  `formatClassifierInput` in Python, asserting it reproduces every golden
 *  example byte-for-byte. See docs/EVAL.md.
 *
 *  CHANGING ANYTHING HERE INVALIDATES AN ALREADY-TRAINED MODEL. Bump
 *  CONTRACT_VERSION if you do; the extension records the contract version on
 *  every event so a mismatch is visible in the data.
 */

import { TASK_LABELS, TAXONOMY_VERSION, type TaskLabel } from './taxonomy.js';

export const CONTRACT_VERSION = '1.0.0';

/** Marks the rolling label-window segment. */
export const CONTEXT_TOKEN = '[CTX]';

/** Marks the prompt segment. */
export const PROMPT_TOKEN = '[PROMPT]';

/** Separator between labels inside the context segment, oldest to newest. */
export const LABEL_SEPARATOR = ' > ';

/** Placeholder when the label window is empty (first prompt of a session). */
export const EMPTY_WINDOW_PLACEHOLDER = 'none';

/**
 * Max prompt characters kept before the string is built. Applied to the
 * whitespace-normalised prompt, counted in UTF-16 code units (JS `.length`),
 * and truncation is a plain slice with no ellipsis. The Python side must count
 * the same way — see the note in the emitted JSON.
 */
export const MAX_PROMPT_CHARS = 1000;

/** Default rolling-window size, N. Overridable via hot-config `params.labelWindowSize`. */
export const DEFAULT_LABEL_WINDOW = 3;

/**
 * Tokenizer settings. These are part of the contract, not an implementation
 * detail: training must tokenize identically or the effective input differs
 * even when the string matches.
 */
export const TOKENIZER_SETTINGS = {
  maxLength: 256,
  truncation: true,
  padding: false,
} as const;

/**
 * Collapse every whitespace run (including newlines and tabs) to a single
 * space and trim. Applied before truncation so the character budget is spent
 * on content rather than formatting.
 */
export function normalizePromptText(text: string): string {
  return text.replace(/\s+/g, ' ').trim();
}

/**
 * Render the rolling label window. Oldest to newest, at most `windowSize`
 * entries, taken from the END of the array (most recent labels win).
 */
export function formatLabelWindow(
  labelWindow: readonly TaskLabel[],
  windowSize: number = DEFAULT_LABEL_WINDOW,
): string {
  if (windowSize <= 0 || labelWindow.length === 0) {
    return EMPTY_WINDOW_PLACEHOLDER;
  }
  const recent = labelWindow.slice(-windowSize);
  return recent.length === 0 ? EMPTY_WINDOW_PLACEHOLDER : recent.join(LABEL_SEPARATOR);
}

/**
 * THE canonical encoding. Nothing else may build a classifier input string.
 *
 *   "[CTX] coding > coding [PROMPT] fix this"
 *   "[CTX] none [PROMPT] summarise the attached paper"
 */
export function formatClassifierInput(
  promptText: string,
  labelWindow: readonly TaskLabel[],
  windowSize: number = DEFAULT_LABEL_WINDOW,
): string {
  const context = formatLabelWindow(labelWindow, windowSize);
  const prompt = normalizePromptText(promptText).slice(0, MAX_PROMPT_CHARS);
  return `${CONTEXT_TOKEN} ${context} ${PROMPT_TOKEN} ${prompt}`;
}

/**
 * Golden examples. The Python training script asserts its reimplementation
 * reproduces these exactly. Do not edit casually — they are the regression
 * test for train/serve skew on both sides of the boundary.
 */
export const GOLDEN_EXAMPLES: ReadonlyArray<{
  promptText: string;
  labelWindow: TaskLabel[];
  windowSize: number;
  expected: string;
}> = [
  {
    promptText: 'fix this',
    labelWindow: ['coding', 'coding'],
    windowSize: 3,
    expected: '[CTX] coding > coding [PROMPT] fix this',
  },
  {
    promptText: 'Summarise the attached paper.',
    labelWindow: [],
    windowSize: 3,
    expected: '[CTX] none [PROMPT] Summarise the attached paper.',
  },
  {
    // Window longer than N: only the last N survive, oldest-to-newest.
    promptText: 'keep going',
    labelWindow: ['writing_editing', 'coding', 'uncertain', 'coding'],
    windowSize: 3,
    expected: '[CTX] coding > uncertain > coding [PROMPT] keep going',
  },
  {
    // Whitespace normalisation: newlines and runs collapse to single spaces.
    promptText: '  write   a\n\nhaiku\tabout rain  ',
    labelWindow: ['creative'],
    windowSize: 3,
    expected: '[CTX] creative [PROMPT] write a haiku about rain',
  },
  {
    // Reserved labels appear in the window verbatim; they are context, not targets.
    promptText: 'and in French?',
    labelWindow: ['classifier_error'],
    windowSize: 1,
    expected: '[CTX] classifier_error [PROMPT] and in French?',
  },
];

/**
 * Machine-readable contract for the offline training script.
 * Written to shared/dist/classifier-contract.json by `npm run emit:contract`.
 */
export function describeContract() {
  return {
    contractVersion: CONTRACT_VERSION,
    taxonomyVersion: TAXONOMY_VERSION,
    labels: [...TASK_LABELS],
    template: `${CONTEXT_TOKEN} {context} ${PROMPT_TOKEN} {prompt}`,
    contextToken: CONTEXT_TOKEN,
    promptToken: PROMPT_TOKEN,
    labelSeparator: LABEL_SEPARATOR,
    emptyWindowPlaceholder: EMPTY_WINDOW_PLACEHOLDER,
    defaultLabelWindow: DEFAULT_LABEL_WINDOW,
    maxPromptChars: MAX_PROMPT_CHARS,
    tokenizer: TOKENIZER_SETTINGS,
    normalization: {
      order: ['collapse_whitespace', 'trim', 'truncate'],
      collapseWhitespaceRegex: '\\s+',
      collapseWhitespaceReplacement: ' ',
      lowercase: false,
      truncation: 'slice_no_ellipsis',
      charCountUnit:
        'UTF-16 code units (JavaScript String.length). In Python, encode to UTF-16 or ' +
        'verify against GOLDEN_EXAMPLES; astral-plane characters (emoji) count as 2.',
    },
    windowOrder: 'oldest_to_newest, last N kept',
    goldenExamples: GOLDEN_EXAMPLES.map((example) => ({ ...example })),
    notes: [
      'The window contains LABELS, never text. Reserved labels (uncertain, classifier_error) may appear in the window but are never training targets.',
      'At eval/training time the window must be reconstructed from the GOLD labels of the preceding prompts in the same session, matching how inference builds it from predicted labels only in production. This is a deliberate, documented asymmetry: see docs/EVAL.md.',
    ],
  };
}
