/*
 * Service-worker-side handle to the offscreen classifier.
 *
 * Ensures the offscreen document exists (creating it lazily and re-creating it
 * if Chrome tore it down), forwards a prompt for classification, and returns
 * the label. The prompt text lives only for the duration of one `classify`
 * call and is not retained here.
 */

import { newEventId } from '../common/ids.ts';
import { coerceLabel, type TaskLabel } from '@switching-costs/shared';

const OFFSCREEN_PATH = 'offscreen.html';

let creating: Promise<void> | null = null;

async function hasOffscreen(): Promise<boolean> {
  // getContexts is the supported way to check; fall back to false if the API
  // shape is unavailable.
  const contexts = await chrome.runtime.getContexts?.({
    contextTypes: ['OFFSCREEN_DOCUMENT' as chrome.runtime.ContextType],
  });
  return Boolean(contexts && contexts.length > 0);
}

async function ensureOffscreen(impl: 'placeholder' | 'onnx', modelAssetPath: string): Promise<void> {
  if (await hasOffscreen()) return;
  if (creating) {
    await creating;
    return;
  }

  creating = (async () => {
    try {
      await chrome.offscreen.createDocument({
        url: OFFSCREEN_PATH,
        // WORKERS: the offscreen doc exists to host the classifier Web Worker.
        reasons: ['WORKERS' as chrome.offscreen.Reason],
        justification:
          'Runs the on-device task classifier in a Web Worker so inference never blocks the page.',
      });
    } catch (error) {
      // A concurrent create wins the race; that is fine.
      if (!String(error).includes('Only a single offscreen')) throw error;
    }
  })();

  await creating;
  creating = null;

  await chrome.runtime.sendMessage({ type: 'CONFIGURE_CLASSIFIER', impl, modelAssetPath });
}

export interface ClassifierHandle {
  classify(input: {
    text: string;
    labelWindow: TaskLabel[];
    windowSize: number;
    confidenceFloor: number;
  }): Promise<{ label: TaskLabel; confidence: number; classifierVersion: string }>;
}

export function classifierHost(getSettings: () => {
  impl: 'placeholder' | 'onnx';
  modelAssetPath: string;
}): ClassifierHandle {
  return {
    async classify(input) {
      const settings = getSettings();
      await ensureOffscreen(settings.impl, settings.modelAssetPath);

      const response = (await chrome.runtime.sendMessage({
        type: 'CLASSIFY',
        requestId: newEventId(),
        text: input.text,
        labelWindow: input.labelWindow,
        windowSize: input.windowSize,
        confidenceFloor: input.confidenceFloor,
      })) as { label?: unknown; confidence?: number; classifierVersion?: string } | undefined;

      return {
        label: coerceLabel(response?.label),
        confidence: typeof response?.confidence === 'number' ? response.confidence : 0,
        classifierVersion: response?.classifierVersion ?? 'unknown',
      };
    },
  };
}
