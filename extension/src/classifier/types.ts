import type { TaskLabel } from '@switching-costs/shared';

export interface ClassificationResult {
  label: TaskLabel;
  confidence: number;
}

/**
 * THE classifier seam.
 *
 *   classify(promptText, labelWindow) -> { label, confidence }
 *
 * `labelWindow` is the last N LABELS, never text. Two implementations satisfy
 * this interface — a placeholder for the pilot and the fine-tuned ONNX encoder
 * for the main wave — and swapping between them is a config value, not a code
 * change.
 *
 * Constraints that hold for every implementation:
 *  - It runs on-device. There is no hosted-inference implementation and there
 *    must never be one: a network call would break the guarantee that prompt
 *    text never leaves the machine.
 *  - It is a fine-tuned encoder, not a generative model: one forward pass,
 *    deterministic, and structurally incapable of emitting a label outside the
 *    taxonomy.
 *  - It never retains the text it is given.
 */
export interface Classifier {
  /** Recorded on every event, so data from different classifier builds is separable. */
  readonly version: string;
  init(): Promise<void>;
  /** Returns a raw label + confidence. The confidence floor is applied by the caller. */
  classify(promptText: string, labelWindow: readonly TaskLabel[], windowSize: number): Promise<ClassificationResult>;
  dispose(): void;
}
