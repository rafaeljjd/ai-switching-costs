import { describe, expect, it } from 'vitest';
import {
  CONTRACT_VERSION,
  formatClassifierInput,
  formatLabelWindow,
  GOLDEN_EXAMPLES,
  MAX_PROMPT_CHARS,
  normalizePromptText,
} from './classifier-contract.js';
import {
  assertNoFreeText,
  makeUsageEvent,
  MAX_STRING_FIELD_CHARS,
  RawTextLeakError,
  validateTelemetryBatch,
} from './telemetry.js';
import { ALL_LABELS, coerceLabel, ERROR_LABEL, TASK_LABELS } from './taxonomy.js';
import { remoteConfigSchema, FALLBACK_CONFIG } from './config.js';

describe('classifier input-format contract', () => {
  // If this test fails, the deployed model was trained on a different string
  // than the one it is being fed. There is no stored text to re-run, so the
  // damage is permanent. Treat a failure here as a release blocker.
  it.each(GOLDEN_EXAMPLES)('reproduces golden example: $expected', (example) => {
    expect(formatClassifierInput(example.promptText, example.labelWindow, example.windowSize)).toBe(
      example.expected,
    );
  });

  it('keeps only the last N labels, oldest-to-newest', () => {
    expect(formatLabelWindow(['coding', 'creative', 'other'], 2)).toBe('creative > other');
  });

  it('uses the placeholder for an empty window and for N=0', () => {
    expect(formatLabelWindow([], 3)).toBe('none');
    expect(formatLabelWindow(['coding'], 0)).toBe('none');
  });

  it('collapses all whitespace before truncating, so the budget buys content', () => {
    expect(normalizePromptText('a\n\n\tb   c ')).toBe('a b c');
  });

  it('truncates the prompt at exactly MAX_PROMPT_CHARS with no ellipsis', () => {
    const long = 'x'.repeat(MAX_PROMPT_CHARS + 500);
    const built = formatClassifierInput(long, []);
    expect(built.endsWith('x')).toBe(true);
    expect(built).toHaveLength(`[CTX] none [PROMPT] `.length + MAX_PROMPT_CHARS);
  });

  it('pins the contract version so a change is a deliberate, reviewed act', () => {
    expect(CONTRACT_VERSION).toBe('1.0.0');
  });
});

describe('taxonomy is closed', () => {
  it('never invents a category at runtime', () => {
    expect(coerceLabel('definitely_not_a_category')).toBe(ERROR_LABEL);
    expect(coerceLabel(undefined)).toBe(ERROR_LABEL);
    expect(coerceLabel('coding')).toBe('coding');
  });

  it('reserved labels are not task categories', () => {
    expect(TASK_LABELS).not.toContain('uncertain');
    expect(TASK_LABELS).not.toContain('classifier_error');
    expect(ALL_LABELS).toContain('uncertain');
  });
});

describe('telemetry cannot carry raw text', () => {
  const event = makeUsageEvent({
    eventId: 'e1',
    platform: 'claude',
    ts: 1_700_000_000_000,
    label: 'coding',
    confidence: 0.9,
    promptChars: 42,
    windowSize: 3,
    sessionId: 's1',
    classifierVersion: 'placeholder-1',
    contractVersion: CONTRACT_VERSION,
    taxonomyVersion: 'provisional-0',
  });

  it('derives the token estimate and exposes no text field', () => {
    expect(event.promptTokensApprox).toBe(11);
    expect(Object.keys(event)).not.toContain('text');
    expect(Object.keys(event)).not.toContain('prompt');
  });

  it('rejects an unknown key rather than silently dropping it', () => {
    const smuggled = { ...event, promptText: 'how do I center a div' };
    expect(() => assertNoFreeText(smuggled)).toThrow(RawTextLeakError);
  });

  it('rejects any string longer than the field cap, whatever the key', () => {
    const smuggled = { ...event, sessionId: 'a'.repeat(MAX_STRING_FIELD_CHARS + 1) };
    expect(() => assertNoFreeText(smuggled)).toThrow(RawTextLeakError);
  });

  it('accepts a well-formed batch', () => {
    const batch = validateTelemetryBatch({
      sentAt: 1_700_000_000_000,
      extensionVersion: '0.1.0',
      events: [event],
      statuses: [],
      errors: [],
    });
    expect(batch.events).toHaveLength(1);
  });

  it('rejects a batch with an extra top-level key', () => {
    expect(() =>
      validateTelemetryBatch({
        sentAt: 1,
        extensionVersion: '0.1.0',
        events: [],
        statuses: [],
        errors: [],
        debugTranscript: 'oops',
      }),
    ).toThrow();
  });
});

describe('bundled fallback config', () => {
  it('validates against the served-config schema', () => {
    expect(() => remoteConfigSchema.parse(FALLBACK_CONFIG)).not.toThrow();
  });

  it('caps a single import attempt below the blinded phase duration', () => {
    // If import could outlast the phase, the phase would run long for one arm.
    expect(FALLBACK_CONFIG.params.importTimeoutMs).toBeLessThan(
      FALLBACK_CONFIG.params.configuringPhaseMs,
    );
  });

  it('ships every plan to every participant, so the config reveals nothing', () => {
    const mechanisms = Object.values(FALLBACK_CONFIG.plans).map((p) => p.importMechanism);
    expect(mechanisms).toContain('none');
    expect(mechanisms).toContain('dom');
  });
});
