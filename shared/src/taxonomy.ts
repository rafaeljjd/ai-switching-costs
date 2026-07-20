/*
 * ============================================================================
 *  TASK TAXONOMY — *** NOT LOCKED. DO NOT RUN THE MAIN WAVE AGAINST THIS. ***
 * ============================================================================
 *
 *  The taxonomy is locked before data collection and can never be revised
 *  afterwards: no prompt text is stored, so reclassification is impossible.
 *  Whatever is in TASK_LABELS when the main wave starts is what the study
 *  measures, permanently.
 *
 *  The list below is a PROVISIONAL placeholder so the logging pipeline can be
 *  exercised end to end during development and the pilot (where the classifier
 *  is a placeholder anyway and accuracy does not matter). The research team
 *  owes the real taxonomy.
 *
 *  TO LOCK:
 *    1. Replace TASK_LABELS with the agreed categories.
 *    2. Bump TAXONOMY_VERSION.
 *    3. Set TAXONOMY_LOCKED = true.
 *  `npm run build` in extension/ refuses to produce a production package while
 *  TAXONOMY_LOCKED is false. Dev builds are unaffected.
 *
 *  The offline fine-tuning protocol consumes this list via
 *  `npm run emit:contract`. Changing it after the model is trained invalidates
 *  the model.
 */

/** Flips to true only when the research team has signed off on TASK_LABELS. */
export const TAXONOMY_LOCKED = false;

/** Bump on every change. Recorded on every event so mixed-version data is detectable. */
export const TAXONOMY_VERSION = 'provisional-0';

/**
 * The K task categories. PROVISIONAL — see banner above.
 */
export const TASK_LABELS = [
  'coding',
  'writing_editing',
  'information_seeking',
  'data_analysis',
  'learning_explanation',
  'brainstorming_ideation',
  'personal_advice',
  'admin_planning',
  'translation_language',
  'creative',
  'image_media',
  'other',
] as const;

/**
 * Reserved label emitted when classifier confidence is below the configured
 * floor. It is NOT a task category: it never appears in TASK_LABELS, is never a
 * training target, and must be treated as missing-at-classification in the
 * analysis rather than as a substantive category.
 */
export const UNCERTAIN_LABEL = 'uncertain';

/** Emitted when the classifier itself failed (model load error, timeout). Operational, not substantive. */
export const ERROR_LABEL = 'classifier_error';

export type TaskCategory = (typeof TASK_LABELS)[number];
export type ReservedLabel = typeof UNCERTAIN_LABEL | typeof ERROR_LABEL;

/** Everything the logger is allowed to emit. Nothing off-taxonomy can ever be stored. */
export type TaskLabel = TaskCategory | ReservedLabel;

/** The full closed set, for validation. */
export const ALL_LABELS: readonly TaskLabel[] = [
  ...TASK_LABELS,
  UNCERTAIN_LABEL,
  ERROR_LABEL,
];

const ALL_LABELS_SET: ReadonlySet<string> = new Set(ALL_LABELS);

export function isTaskLabel(value: unknown): value is TaskLabel {
  return typeof value === 'string' && ALL_LABELS_SET.has(value);
}

/**
 * Coerce a classifier output to the closed label set. The classifier can never
 * emit anything off-taxonomy; if it somehow does, that is a bug and we record
 * it as an error rather than inventing a category at runtime.
 */
export function coerceLabel(value: unknown): TaskLabel {
  return isTaskLabel(value) ? value : ERROR_LABEL;
}

/**
 * Categories the memory-export prompt asks ChatGPT to sort items into.
 * Used only to compute coarse export metadata (which categories were present).
 * Fixed alongside the export prompt text.
 */
export const MEMORY_CATEGORIES = [
  'instructions',
  'identity',
  'career',
  'projects',
  'preferences',
] as const;

export type MemoryCategory = (typeof MEMORY_CATEGORIES)[number];
