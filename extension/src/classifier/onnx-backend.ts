/*
 * ============================================================================
 *  ONNX CLASSIFIER — the main-wave model slot
 * ============================================================================
 *
 *  Built as its own bundle and imported dynamically by the worker only when
 *  the hot-config sets `classifierImpl: "onnx"`. That keeps transformers.js out
 *  of the pilot build's static graph: a pilot participant never loads it, and a
 *  build problem in this file cannot break pilot data collection.
 *
 *  DROPPING IN THE FINE-TUNED MODEL (no code changes required):
 *    1. Put the exported model in extension/assets/models/task-classifier/
 *       (onnx/model_quantized.onnx, config.json, tokenizer.json,
 *        tokenizer_config.json, special_tokens_map.json)
 *    2. Put the onnxruntime-web wasm binaries in extension/assets/ort/
 *    3. Set params.classifierImpl = "onnx" in the served config
 *    4. Verify with eval mode (docs/EVAL.md) that the quantized artefact
 *       reproduces the confusion matrix measured offline in PyTorch.
 *
 *  Everything is loaded from extension assets. `allowRemoteModels` is false and
 *  must stay false: a remote fetch would both violate MV3's no-remote-code rule
 *  and put participant infrastructure on the network path for inference.
 */

import { env, pipeline, type TextClassificationPipeline } from '@huggingface/transformers';
import { coerceLabel, formatClassifierInput, TOKENIZER_SETTINGS, type TaskLabel } from '@switching-costs/shared';
import type { ClassificationResult, Classifier } from './types.ts';

export interface OnnxClassifierOptions {
  /** Extension asset root, e.g. chrome-extension://<id>/ — passed in because chrome.* is not available in a worker. */
  assetBase: string;
  /** Model directory relative to the asset root. */
  modelAssetPath: string;
}

export class OnnxClassifier implements Classifier {
  readonly version: string;
  private pipe: TextClassificationPipeline | null = null;
  private readonly options: OnnxClassifierOptions;

  constructor(options: OnnxClassifierOptions) {
    this.options = options;
    this.version = `onnx:${options.modelAssetPath}`;
  }

  async init(): Promise<void> {
    // No network, ever. Both flags matter: allowRemoteModels stops model
    // fetches, allowLocalModels enables the extension-asset path below.
    env.allowRemoteModels = false;
    env.allowLocalModels = true;
    env.localModelPath = `${this.options.assetBase}`;
    // wasmPaths points at the bundled onnxruntime-web binaries; nothing is
    // fetched from a CDN (that would break MV3 CSP and the no-network rule).
    const wasmBackend = env.backends.onnx.wasm;
    if (wasmBackend) wasmBackend.wasmPaths = `${this.options.assetBase}ort/`;

    this.pipe = (await pipeline('text-classification', this.options.modelAssetPath, {
      // int8-quantized weights: the artefact the offline protocol produces and
      // eval mode validates.
      dtype: 'q8',
      // WebGPU where available, WASM otherwise. Chrome-only target, so this is
      // the whole compatibility surface.
      device: 'webgpu',
    })) as TextClassificationPipeline;
  }

  async classify(
    promptText: string,
    labelWindow: readonly TaskLabel[],
    windowSize: number,
  ): Promise<ClassificationResult> {
    if (!this.pipe) throw new Error('OnnxClassifier.init() was not awaited');

    // Same function the training script reimplements and asserts against. If
    // this ever diverges from training, field accuracy collapses silently and
    // there is no stored text with which to notice.
    const input = formatClassifierInput(promptText, labelWindow, windowSize);

    const output = (await this.pipe(input, {
      top_k: 1,
      truncation: TOKENIZER_SETTINGS.truncation,
      max_length: TOKENIZER_SETTINGS.maxLength,
    } as Record<string, unknown>)) as unknown;

    const first = Array.isArray(output) ? output[0] : output;
    const record = (Array.isArray(first) ? first[0] : first) as { label?: unknown; score?: unknown };

    return {
      // The model's head is trained on the taxonomy, so this should always
      // pass. coerceLabel exists so that a mismatched model file degrades to a
      // recorded error rather than writing an off-taxonomy category.
      label: coerceLabel(record?.label),
      confidence: typeof record?.score === 'number' ? record.score : 0,
    };
  }

  dispose(): void {
    void this.pipe?.dispose?.();
    this.pipe = null;
  }
}

/** Entry point the worker calls after dynamically importing this bundle. */
export function createOnnxClassifier(options: OnnxClassifierOptions): Classifier {
  return new OnnxClassifier(options);
}
