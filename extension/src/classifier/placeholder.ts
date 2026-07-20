/*
 * ============================================================================
 *  PLACEHOLDER CLASSIFIER — pilot only
 * ============================================================================
 *
 *  Accuracy is meaningless here, and deliberately so. During the pilot the job
 *  is to collect labelled text with which to TRAIN the real classifier, so
 *  nothing depends on these labels being right. What this class does is
 *  exercise the whole pipeline — the canonical input format, the rolling label
 *  window, the confidence floor, the event schema, the sync queue — so that
 *  when the fine-tuned model drops into the slot, the only new thing in the
 *  system is the model.
 *
 *  It is deterministic (a hash, not a random draw) so the same prompt yields
 *  the same label within a run. That makes the pipeline testable and makes
 *  eval-mode output reproducible.
 *
 *  Confidences are spread across the range on purpose, so the floor -> uncertain
 *  path is genuinely exercised in the pilot rather than first meeting reality
 *  in the main wave.
 */

import { formatClassifierInput, TASK_LABELS, type TaskLabel } from '@switching-costs/shared';
import type { ClassificationResult, Classifier } from './types.ts';

/** FNV-1a. Small, fast, and stable across runs — the only properties that matter. */
function hash(text: string): number {
  let value = 0x811c9dc5;
  for (let i = 0; i < text.length; i += 1) {
    value ^= text.charCodeAt(i);
    value = Math.imul(value, 0x01000193) >>> 0;
  }
  return value >>> 0;
}

export class PlaceholderClassifier implements Classifier {
  readonly version = 'placeholder-1';

  async init(): Promise<void> {
    // Nothing to load. The placeholder exists precisely so the pilot does not
    // depend on a model artefact that does not exist yet.
  }

  async classify(
    promptText: string,
    labelWindow: readonly TaskLabel[],
    windowSize: number,
  ): Promise<ClassificationResult> {
    // Build the input through the SAME canonical function the real model uses.
    // Doing it here too means the format is exercised on every pilot prompt,
    // so a mistake in it surfaces during the pilot rather than after the main
    // wave has been collected against a model that expects something else.
    const encoded = formatClassifierInput(promptText, labelWindow, windowSize);
    const digest = hash(encoded);

    const label = TASK_LABELS[digest % TASK_LABELS.length] as TaskLabel;
    // 0.30 .. 0.99, so roughly a fifth of prompts land under a 0.5 floor.
    const confidence = 0.3 + ((digest >>> 8) % 700) / 1000;

    return { label, confidence };
  }

  dispose(): void {
    // No resources held.
  }
}
