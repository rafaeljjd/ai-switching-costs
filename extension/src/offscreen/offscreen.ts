/*
 * Offscreen document: owns the classifier Web Worker and relays between it and
 * the service worker.
 *
 * Text passes through here in memory and is not retained. This file has no
 * chrome.storage access and makes no network calls.
 */

const worker = new Worker(chrome.runtime.getURL('worker.js'), { type: 'module' });

type PendingResolver = (value: {
  label: string;
  confidence: number;
  classifierVersion: string;
}) => void;

const pending = new Map<string, PendingResolver>();

worker.addEventListener('message', (event: MessageEvent) => {
  const data = event.data as {
    type: string;
    requestId?: string;
    label?: string;
    confidence?: number;
    classifierVersion?: string;
    impl?: string;
  };

  if (data.type === 'CLASSIFY_RESULT' && data.requestId) {
    const resolve = pending.get(data.requestId);
    pending.delete(data.requestId);
    resolve?.({
      label: data.label ?? 'classifier_error',
      confidence: data.confidence ?? 0,
      classifierVersion: data.classifierVersion ?? 'unknown',
    });
    return;
  }

  if (data.type === 'INIT_FAILED') {
    // Surfaced to the service worker so it becomes error telemetry: the team
    // needs to know a participant silently fell back to the placeholder.
    void chrome.runtime.sendMessage({ type: 'CLASSIFIER_INIT_FAILED', impl: data.impl });
  }
});

chrome.runtime.onMessage.addListener((message, _sender, sendResponse) => {
  if (message?.type === 'CONFIGURE_CLASSIFIER') {
    worker.postMessage({
      type: 'INIT',
      impl: message.impl,
      // chrome.* is unavailable inside the worker, so the asset root is passed
      // in from here.
      assetBase: chrome.runtime.getURL(''),
      modelAssetPath: message.modelAssetPath,
    });
    sendResponse({ ok: true });
    return false;
  }

  if (message?.type === 'CLASSIFY') {
    pending.set(message.requestId, (result) => sendResponse(result));

    worker.postMessage({
      type: 'CLASSIFY',
      requestId: message.requestId,
      text: message.text,
      labelWindow: message.labelWindow,
      windowSize: message.windowSize,
      confidenceFloor: message.confidenceFloor,
    });

    // A stuck worker must not strand the caller holding the prompt text.
    setTimeout(() => {
      if (pending.delete(message.requestId)) {
        sendResponse({ label: 'classifier_error', confidence: 0, classifierVersion: 'timeout' });
      }
    }, 10_000);

    return true; // async sendResponse
  }

  return false;
});
