/*
 * ============================================================================
 *  CLASSIFIER WORKER — where prompt text ends its life
 * ============================================================================
 *
 *  Runs inside a Web Worker owned by the offscreen document, so inference never
 *  blocks the participant's typing and never competes with the page.
 *
 *  This worker has no access to chrome.storage (workers do not get chrome.*)
 *  and makes no network requests. That is not an accident of construction —
 *  it is the reason the text is allowed in here at all. The only thing that
 *  leaves is { label, confidence }.
 *
 *  Applying the confidence floor is this file's job, in one place, so there is
 *  exactly one definition of "too unsure to call it".
 */

import { UNCERTAIN_LABEL, ERROR_LABEL, type TaskLabel } from '@switching-costs/shared';
import { PlaceholderClassifier } from '../classifier/placeholder.ts';
import type { Classifier } from '../classifier/types.ts';

interface InitMessage {
  type: 'INIT';
  impl: 'placeholder' | 'onnx';
  assetBase: string;
  modelAssetPath: string;
}

interface ClassifyMessage {
  type: 'CLASSIFY';
  requestId: string;
  text: string;
  labelWindow: TaskLabel[];
  windowSize: number;
  confidenceFloor: number;
}

type IncomingMessage = InitMessage | ClassifyMessage;

let classifier: Classifier | null = null;
let ready: Promise<void> | null = null;
let currentImpl: 'placeholder' | 'onnx' = 'placeholder';

async function buildClassifier(message: InitMessage): Promise<Classifier> {
  if (message.impl === 'onnx') {
    // Dynamic import: transformers.js is only fetched when the real model is
    // switched on. The pilot never pays for it.
    const module = await import(`${message.assetBase}onnx-backend.js`);
    const factory = module.createOnnxClassifier as (options: {
      assetBase: string;
      modelAssetPath: string;
    }) => Classifier;
    return factory({ assetBase: message.assetBase, modelAssetPath: message.modelAssetPath });
  }
  return new PlaceholderClassifier();
}

async function initialise(message: InitMessage): Promise<void> {
  const next = await buildClassifier(message);
  await next.init();
  classifier?.dispose();
  classifier = next;
  currentImpl = message.impl;
}

self.addEventListener('message', (event: MessageEvent<IncomingMessage>) => {
  const message = event.data;

  if (message.type === 'INIT') {
    ready = initialise(message).catch((error) => {
      // Fall back to the placeholder rather than dropping every prompt on the
      // floor. A run that logs the wrong labels is recoverable at analysis
      // time (the classifier version is on every event); a run that logs
      // nothing is not.
      console.warn('[worker] classifier init failed; falling back to placeholder', String(error).slice(0, 200));
      classifier = new PlaceholderClassifier();
      currentImpl = 'placeholder';
      self.postMessage({ type: 'INIT_FAILED', impl: message.impl });
      return classifier.init();
    });
    void ready.then(() => self.postMessage({ type: 'READY', impl: currentImpl }));
    return;
  }

  if (message.type === 'CLASSIFY') {
    void (async () => {
      let label: TaskLabel = ERROR_LABEL;
      let confidence = 0;
      let version = 'uninitialised';

      try {
        if (ready) await ready;
        if (!classifier) {
          classifier = new PlaceholderClassifier();
          await classifier.init();
        }
        version = classifier.version;

        const result = await classifier.classify(message.text, message.labelWindow, message.windowSize);
        confidence = result.confidence;
        // Below the floor we record `uncertain` rather than forcing a guess.
        // A wrong confident label is measurement error that looks like signal;
        // an explicit `uncertain` is measurement error that looks like what it
        // is, and the analysis can treat it as missing.
        label = confidence >= message.confidenceFloor ? result.label : UNCERTAIN_LABEL;
      } catch (error) {
        // Never log the text — not even on the failure path, especially not on
        // the failure path.
        console.warn('[worker] inference failed', String(error).slice(0, 200));
        label = ERROR_LABEL;
        confidence = 0;
      }

      self.postMessage({
        type: 'CLASSIFY_RESULT',
        requestId: message.requestId,
        label,
        confidence,
        classifierVersion: version,
      });
      // `message.text` goes out of scope here and is never referenced again.
    })();
  }
});
