/*
 * ============================================================================
 *  TELEMETRY CONTRACT — enforces "no raw text ever leaves the device"
 * ============================================================================
 *
 *  This is enforcement layer 1 (types) and layer 2/3 (runtime, both sides).
 *  The design rule: there is NO field anywhere in this file that accepts
 *  free-form participant text. Not optional, not nullable, not "notes".
 *  If you find yourself adding one, you are breaking the study's privacy
 *  posture and the consent form's central promise. Don't.
 *
 *  Every schema is `.strict()`, so unknown keys are a hard error rather than
 *  being silently dropped — a dropped key would let a bug ship unnoticed on
 *  the client and only fail closed on the server.
 */

import { z } from 'zod';
import { ALL_LABELS, MEMORY_CATEGORIES, type TaskLabel } from './taxonomy.js';

export const PLATFORMS = ['claude', 'chatgpt'] as const;
export type Platform = (typeof PLATFORMS)[number];

/**
 * Hard cap on any string field in any outbound payload. Every string in these
 * schemas is a code, an id, or an enum member — none legitimately approaches
 * this. The cap is a backstop against a future edit smuggling text through a
 * field that was meant to hold an identifier.
 */
export const MAX_STRING_FIELD_CHARS = 128;

const shortString = z.string().max(MAX_STRING_FIELD_CHARS);
const labelSchema = z.enum(ALL_LABELS as unknown as [TaskLabel, ...TaskLabel[]]);
const platformSchema = z.enum(PLATFORMS);

/* -------------------------------------------------------------------------- */
/* Usage events — the scientific payload                                       */
/* -------------------------------------------------------------------------- */

export const usageEventSchema = z
  .object({
    eventId: shortString,
    platform: platformSchema,
    /** Epoch millis at prompt submission. */
    ts: z.number().int().nonnegative(),
    label: labelSchema,
    confidence: z.number().min(0).max(1),
    /** Characters in the normalised prompt. The text itself is long gone. */
    promptChars: z.number().int().nonnegative(),
    /** Rough token estimate (chars/4). Never the text. */
    promptTokensApprox: z.number().int().nonnegative(),
    /** How many labels were in the rolling window for this inference. */
    windowSize: z.number().int().nonnegative(),
    /** Opaque per-session id, rotated on idle/conversation change. Not linkable to content. */
    sessionId: shortString,
    classifierVersion: shortString,
    contractVersion: shortString,
    taxonomyVersion: shortString,
  })
  .strict();

export type UsageEvent = z.infer<typeof usageEventSchema>;

/**
 * The ONLY way to construct a UsageEvent. Note what it does not take: text.
 * Callers hold the prompt string; this function never sees it. The caller
 * computes `promptChars` and drops its reference before the event exists.
 */
export function makeUsageEvent(input: {
  eventId: string;
  platform: Platform;
  ts: number;
  label: TaskLabel;
  confidence: number;
  promptChars: number;
  windowSize: number;
  sessionId: string;
  classifierVersion: string;
  contractVersion: string;
  taxonomyVersion: string;
}): UsageEvent {
  return usageEventSchema.parse({
    eventId: input.eventId,
    platform: input.platform,
    ts: input.ts,
    label: input.label,
    confidence: input.confidence,
    promptChars: input.promptChars,
    promptTokensApprox: Math.ceil(input.promptChars / 4),
    windowSize: input.windowSize,
    sessionId: input.sessionId,
    classifierVersion: input.classifierVersion,
    contractVersion: input.contractVersion,
    taxonomyVersion: input.taxonomyVersion,
  });
}

/* -------------------------------------------------------------------------- */
/* Export metadata — the treatment-intensity measure                           */
/* -------------------------------------------------------------------------- */

/**
 * Everything we keep from the ChatGPT memory export. Counts and category
 * presence only; the export text is discarded the moment this is computed.
 */
export const exportMetadataSchema = z
  .object({
    itemCount: z.number().int().nonnegative(),
    wordCount: z.number().int().nonnegative(),
    charCount: z.number().int().nonnegative(),
    categoriesPresent: z.array(z.enum(MEMORY_CATEGORIES)).max(MEMORY_CATEGORIES.length),
    /** Items per category, same keys as categoriesPresent. */
    itemsByCategory: z.record(z.enum(MEMORY_CATEGORIES), z.number().int().nonnegative()),
    capturedAt: z.number().int().nonnegative(),
  })
  .strict();

export type ExportMetadata = z.infer<typeof exportMetadataSchema>;

/* -------------------------------------------------------------------------- */
/* Status flags — operational milestones                                       */
/* -------------------------------------------------------------------------- */

export const STATUS_KEYS = [
  'consent_recorded',
  'enrolled',
  'join_code_shown',
  'redemption_started',
  'redemption_complete',
  'export_captured',
  'configure_started',
  'configure_complete',
  /** Portability only. Never surfaced to the participant. */
  'import_success',
  'deletion_before_observed',
  'deletion_after_observed',
  'endline_verification_done',
  'withdrawn',
] as const;

export type StatusKey = (typeof STATUS_KEYS)[number];

export const statusUpdateSchema = z
  .object({
    key: z.enum(STATUS_KEYS),
    value: z.boolean(),
    ts: z.number().int().nonnegative(),
    /**
     * Structured detail only. `exportMetadata` is the sole payload-bearing
     * field in the entire telemetry surface, and its schema is counts-only.
     */
    exportMetadata: exportMetadataSchema.optional(),
    /** Observed memory/history state for deletion-compliance steps: counts, not content. */
    observedItemCount: z.number().int().nonnegative().optional(),
  })
  .strict();

export type StatusUpdate = z.infer<typeof statusUpdateSchema>;

/* -------------------------------------------------------------------------- */
/* Error telemetry — where a run broke, per participant                        */
/* -------------------------------------------------------------------------- */

export const ERROR_STEPS = [
  'enroll',
  'config_fetch',
  'redemption',
  'export',
  'configure',
  'import',
  'logging',
  'classifier',
  'deletion',
  'endline',
  'sync',
  'withdraw',
] as const;

export type ErrorStep = (typeof ERROR_STEPS)[number];

export const ERROR_CODES = [
  'selector_miss',
  'network_error',
  'auth_error',
  'timeout',
  'model_load_failed',
  'inference_failed',
  'offscreen_unavailable',
  'tab_error',
  'unexpected_page_state',
  'schema_rejected',
  'unknown',
] as const;

export type ErrorCode = (typeof ERROR_CODES)[number];

export const errorReportSchema = z
  .object({
    step: z.enum(ERROR_STEPS),
    code: z.enum(ERROR_CODES),
    /** Which hot-config selector key failed, when code === 'selector_miss'. */
    selectorKey: shortString.optional(),
    platform: platformSchema.optional(),
    ts: z.number().int().nonnegative(),
    /**
     * Bounded, non-content detail: an HTTP status, an exception NAME, a config
     * version. Never a message body, never page text, never a stack trace
     * (stacks can contain URLs with query params).
     */
    detail: shortString.optional(),
  })
  .strict();

export type ErrorReport = z.infer<typeof errorReportSchema>;

/* -------------------------------------------------------------------------- */
/* Sync envelope                                                               */
/* -------------------------------------------------------------------------- */

export const telemetryBatchSchema = z
  .object({
    /** Client clock at send, for drift diagnostics. */
    sentAt: z.number().int().nonnegative(),
    extensionVersion: shortString,
    events: z.array(usageEventSchema).max(500),
    statuses: z.array(statusUpdateSchema).max(100),
    errors: z.array(errorReportSchema).max(100),
  })
  .strict();

export type TelemetryBatch = z.infer<typeof telemetryBatchSchema>;

/* -------------------------------------------------------------------------- */
/* Enforcement layer 2: runtime whitelist assertion before any fetch           */
/* -------------------------------------------------------------------------- */

/**
 * Keys permitted anywhere in an outbound telemetry payload. Anything else is a
 * bug, and we would rather drop the batch than transmit it.
 */
const ALLOWED_KEYS: ReadonlySet<string> = new Set([
  ...Object.keys(telemetryBatchSchema.shape),
  ...Object.keys(usageEventSchema.shape),
  ...Object.keys(statusUpdateSchema.shape),
  ...Object.keys(errorReportSchema.shape),
  ...Object.keys(exportMetadataSchema.shape),
  ...MEMORY_CATEGORIES,
]);

export class RawTextLeakError extends Error {
  constructor(public readonly path: string, reason: string) {
    super(`Refusing to transmit telemetry: ${reason} at ${path}`);
    this.name = 'RawTextLeakError';
  }
}

/**
 * Belt-and-braces check run immediately before serialising a batch for the
 * network. Walks the whole object graph and rejects (a) any key not on the
 * whitelist and (b) any string longer than the field cap. Cheap, and it turns
 * "someone added a text field" from a silent privacy breach into a loud crash
 * in development.
 */
export function assertNoFreeText(value: unknown, path = '$'): void {
  if (value === null || value === undefined) return;

  if (typeof value === 'string') {
    if (value.length > MAX_STRING_FIELD_CHARS) {
      throw new RawTextLeakError(
        path,
        `string of ${value.length} chars exceeds the ${MAX_STRING_FIELD_CHARS}-char field cap`,
      );
    }
    return;
  }

  if (typeof value === 'number' || typeof value === 'boolean') return;

  if (Array.isArray(value)) {
    value.forEach((item, index) => assertNoFreeText(item, `${path}[${index}]`));
    return;
  }

  if (typeof value === 'object') {
    for (const [key, child] of Object.entries(value)) {
      if (!ALLOWED_KEYS.has(key)) {
        throw new RawTextLeakError(`${path}.${key}`, `key "${key}" is not on the telemetry whitelist`);
      }
      assertNoFreeText(child, `${path}.${key}`);
    }
    return;
  }

  throw new RawTextLeakError(path, `unsupported value type "${typeof value}"`);
}

/** Parse + whitelist check. Use this on both the client (before send) and the server (on receive). */
export function validateTelemetryBatch(payload: unknown): TelemetryBatch {
  const parsed = telemetryBatchSchema.parse(payload);
  assertNoFreeText(parsed);
  return parsed;
}
