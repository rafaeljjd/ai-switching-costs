/*
 * ============================================================================
 *  SERVICE WORKER — the coordinator
 * ============================================================================
 *
 *  Owns state, the backend client, the classifier host, the sync schedule, and
 *  the step-driven onboarding flow. Content scripts and UI pages talk only to
 *  this worker; it is the one place that holds the token and the queue.
 *
 *  The invariant this file must never break: prompt/export text enters via a
 *  message, is turned into a label or into counts, and its reference is
 *  dropped in the same handler. Nothing text-shaped is ever passed to
 *  updateState().
 */

import {
  type ErrorReport,
  type Platform,
  type StatusUpdate,
} from '@switching-costs/shared';
import { getState, isEnrolled, updateState, clearState } from './state.ts';
import * as api from './api-client.ts';
import { ApiError } from './api-client.ts';
import { classifierHost } from './classifier-host.ts';
import { logPrompt, resetWindows } from './logging.ts';
import { flush, trimQueue } from './sync.ts';
import { runConfigurePhase } from './configure.ts';
import { computeExportMetadata } from '../common/export-metadata.ts';
import { CONSENT_VERSION } from '../common/copy.ts';
import type { ExtensionMessage } from '../common/messages.ts';

const SYNC_ALARM = 'telemetry-sync';
const CONFIG_ALARM = 'config-refresh';

const classifier = classifierHost(() => {
  // Read from the latest cached config each call; the placeholder is the safe
  // default before any config has been fetched.
  return currentClassifierSettings;
});

let currentClassifierSettings: { impl: 'placeholder' | 'onnx'; modelAssetPath: string } = {
  impl: 'placeholder',
  modelAssetPath: 'models/task-classifier',
};

/* -- Telemetry helpers ----------------------------------------------------- */

async function queueStatus(update: StatusUpdate): Promise<void> {
  await updateState((state) => {
    state.queue.statuses.push(update);
  });
  void flush(Date.now());
}

async function queueError(report: ErrorReport): Promise<void> {
  await updateState((state) => {
    state.queue.errors.push(report);
    state.lastErrorStep = report.step;
  });
  void flush(Date.now());
}

/* -- Enrollment ------------------------------------------------------------ */

async function recordConsentAndEnroll(consentVersion: string, ts: number): Promise<void> {
  await updateState((state) => {
    state.consentRecorded = true;
    state.consentVersion = consentVersion;
    state.consentedAt = ts;
  });

  const state = await getState();
  if (isEnrolled(state)) return;

  try {
    const response = await api.enroll({
      consentVersion,
      consentedAt: ts,
      extensionVersion: chrome.runtime.getManifest().version,
    });
    // The response carries NO arm. We store the id, token, join code, gift
    // link — and nothing that identifies the condition.
    await updateState((draft) => {
      draft.participantId = response.participantId;
      draft.token = response.token;
      draft.joinCode = response.joinCode;
      draft.giftLink = response.giftLink;
      draft.currentStepId = 'show_join_code';
    });
    await refreshConfig();
    await refreshStep();
  } catch (error) {
    const code = error instanceof ApiError ? String(error.status) : 'network';
    await queueError({ step: 'enroll', code: 'network_error', ts: Date.now(), detail: code });
    throw error;
  }
}

/* -- Config ---------------------------------------------------------------- */

async function refreshConfig(): Promise<void> {
  const state = await getState();
  if (!state.token) return;

  try {
    const config = await api.fetchConfig(state.token, null);
    if (!config) return;

    await updateState((draft) => {
      draft.config = config;
      draft.configFetchedAt = Date.now();
    });

    currentClassifierSettings = {
      impl: config.params.classifierImpl,
      modelAssetPath: config.params.modelAssetPath,
    };

    // Push the (possibly changed) selectors + enabled flag to content scripts.
    await broadcastConfig();
  } catch (error) {
    const code = error instanceof ApiError ? String(error.status) : 'network';
    await queueError({ step: 'config_fetch', code: 'network_error', ts: Date.now(), detail: code });
  }
}

async function broadcastConfig(): Promise<void> {
  const state = await getState();
  if (!state.config) return;
  const enabled = !state.withdrawn && state.config.params.loggingEnabled;

  for (const pattern of ['https://claude.ai/*', 'https://chatgpt.com/*', 'https://chat.openai.com/*']) {
    const tabs = await chrome.tabs.query({ url: pattern });
    for (const tab of tabs) {
      if (tab.id === undefined) continue;
      chrome.tabs
        .sendMessage(tab.id, { type: 'CONFIG_UPDATED', config: state.config, enabled })
        .catch(() => undefined);
    }
  }
}

/* -- Steps ----------------------------------------------------------------- */

async function refreshStep(): Promise<void> {
  const state = await getState();
  if (!state.token) return;
  try {
    const program = await api.fetchNextStep(state.token);
    await updateState((draft) => {
      draft.currentStepId = program.currentStepId;
      const configure = program.steps.find((step) => step.kind === 'configure');
      // The duration is stored so the UI can render an identical progress bar.
      // The plan code is NOT stored — it is used only transiently in the
      // configure handler.
      if (configure?.durationMs && !draft.configurePhase) {
        draft._pendingConfigure = configure.plan
          ? { plan: configure.plan, durationMs: configure.durationMs }
          : null;
      }
    });
  } catch {
    /* offline; the UI falls back to the last known step */
  }
}

async function completeStep(stepId: string, success: boolean): Promise<void> {
  const state = await getState();
  if (!state.token) return;
  try {
    const program = await api.completeStep(state.token, { stepId, ts: Date.now(), success });
    await updateState((draft) => {
      draft.currentStepId = program.currentStepId;
    });
  } catch (error) {
    const code = error instanceof ApiError ? String(error.status) : 'network';
    await queueError({ step: 'sync', code: 'network_error', ts: Date.now(), detail: code });
  }
}

/* -- Redemption ------------------------------------------------------------ */

async function onClaudeLoggedIn(paidPlan: boolean): Promise<void> {
  const state = await getState();
  if (state.redemptionComplete || !state.token) return;
  // Redemption is confirmed by a paid-plan marker; a bare login is not enough,
  // since the participant may have had a free Claude account already.
  if (!paidPlan) return;

  const ts = Date.now();
  await updateState((draft) => {
    draft.redemptionComplete = true;
    draft.redemptionAt = ts;
  });
  // Redemption timing is a study variable.
  await queueStatus({ key: 'redemption_complete', value: true, ts });
  if (state.currentStepId === 'redeem') await completeStep('redeem', true);
}

/* -- Export capture + configure -------------------------------------------- */

async function handleExport(text: string, ts: number): Promise<void> {
  // Compute counts, then discard. This is the ONLY thing done with the export
  // text besides handing it to the (possibly no-op) import.
  const metadata = computeExportMetadata(text, ts);

  await updateState((draft) => {
    draft.exportMetadata = metadata;
  });
  await queueStatus({ key: 'export_captured', value: true, ts, exportMetadata: metadata });

  const state = await getState();
  if (state.currentStepId === 'capture_export') await completeStep('capture_export', true);

  // Kick off the blinded configure phase, handing the text straight through.
  // handleExport holds the only reference to `text`; runConfigure releases it.
  await runConfigure(text);
}

let configureRunning = false;

async function runConfigure(exportText: string): Promise<void> {
  if (configureRunning) return;
  configureRunning = true;

  const state = await getState();
  const pending = state._pendingConfigure;
  const config = state.config;

  if (!config) {
    configureRunning = false;
    return;
  }

  const durationMs = pending?.durationMs ?? config.params.configuringPhaseMs;
  const startedAt = Date.now();

  // The UI reads this and shows the identical progress bar for `durationMs`,
  // whatever the arm.
  await updateState((draft) => {
    draft.configurePhase = { startedAt, durationMs };
  });

  try {
    await runConfigurePhase({
      // An absent plan (control, or config not yet loaded) resolves to no-op.
      planCode: pending?.plan ?? '__noop__',
      exportText,
      config,
      emitStatus: (update) => void queueStatus(update),
      emitError: (report) => void queueError(report),
    });
  } finally {
    // Release the text reference and clear the pending plan.
    exportText = '';
    await updateState((draft) => {
      draft._pendingConfigure = null;
    });
    if (state.currentStepId === 'configure') await completeStep('configure', true);
    configureRunning = false;
  }
}

/* -- Withdrawal ------------------------------------------------------------ */

async function handleWithdraw(): Promise<void> {
  const state = await getState();
  if (state.token) {
    try {
      await api.withdraw(state.token, Date.now());
    } catch {
      /* best effort; local wipe happens regardless */
    }
  }
  resetWindows();
  await clearState();
  await broadcastConfig(); // pushes enabled:false -> content scripts go inert
}

/* -- Prompt logging -------------------------------------------------------- */

async function handlePrompt(platform: Platform, text: string, conversationKey: string, ts: number): Promise<void> {
  const state = await getState();
  if (state.withdrawn || !state.config?.params.loggingEnabled) return;
  if (!isEnrolled(state)) return;

  const params = state.config.params;

  try {
    const event = await logPrompt(
      {
        platform,
        text, // ephemeral; logPrompt drops it
        conversationKey,
        ts,
        windowSize: params.labelWindowSize,
        confidenceFloor: params.confidenceFloor,
        idleResetMs: params.idleResetMs,
      },
      classifier,
    );
    if (!event) return;

    await updateState((draft) => {
      draft.queue.events.push(event);
      trimQueue(draft);
    });
    void flush(Date.now());
  } catch (error) {
    await queueError({
      step: 'classifier',
      code: 'inference_failed',
      platform,
      ts: Date.now(),
      detail: String(error).slice(0, 60),
    });
  }
}

/* -- Message routing ------------------------------------------------------- */

chrome.runtime.onMessage.addListener((message: ExtensionMessage & { type: string }, _sender, sendResponse) => {
  void (async () => {
    switch (message.type) {
      case 'PROMPT_SUBMITTED':
        await handlePrompt(message.platform, message.text, message.conversationKey, message.ts);
        sendResponse({ ok: true });
        break;

      case 'PAGE_STATE': {
        if (message.platform === 'claude' && message.loggedIn) {
          await onClaudeLoggedIn(Boolean(message.paidPlan));
        }
        // Deletion-compliance observation: record counts, never content.
        if (message.platform === 'chatgpt' && typeof message.memoryItemCount === 'number') {
          await handleDeletionObservation(message.memoryItemCount);
        }
        sendResponse({ ok: true });
        break;
      }

      case 'SELECTOR_MISS':
        await queueError({
          step: 'logging',
          code: 'selector_miss',
          platform: message.platform,
          selectorKey: message.selectorKey,
          ts: message.ts,
        });
        sendResponse({ ok: true });
        break;

      case 'GET_CONFIG': {
        const state = await getState();
        sendResponse({ config: state.config, enabled: !state.withdrawn && Boolean(state.config?.params.loggingEnabled) });
        break;
      }

      case 'GET_UI_STATE': {
        sendResponse(await buildUiState());
        break;
      }

      case 'RECORD_CONSENT':
        try {
          await recordConsentAndEnroll(message.consentVersion ?? CONSENT_VERSION, message.ts);
          sendResponse({ ok: true, state: await buildUiState() });
        } catch {
          sendResponse({ ok: false, error: 'enroll_failed' });
        }
        break;

      case 'SUBMIT_EXPORT':
        await handleExport(message.text, message.ts);
        sendResponse({ ok: true, state: await buildUiState() });
        break;

      case 'COMPLETE_STEP':
        await completeStep(message.stepId, message.success);
        sendResponse({ ok: true, state: await buildUiState() });
        break;

      case 'WITHDRAW':
        await handleWithdraw();
        sendResponse({ ok: true });
        break;

      case 'OPEN_ONBOARDING':
        await chrome.tabs.create({ url: chrome.runtime.getURL('onboarding.html') });
        sendResponse({ ok: true });
        break;

      default:
        sendResponse({ ok: false, error: 'unknown_message' });
    }
  })();

  return true; // async sendResponse
});

async function handleDeletionObservation(itemCount: number): Promise<void> {
  const state = await getState();
  // First observation during the deletion step is "before"; a later, lower one
  // is "after". Counts only.
  if (state.currentStepId !== 'verify_deletion') return;
  const ts = Date.now();
  if (state.deletionBefore === null) {
    await updateState((draft) => {
      draft.deletionBefore = itemCount;
    });
    await queueStatus({ key: 'deletion_before_observed', value: true, ts, observedItemCount: itemCount });
  } else if (itemCount <= state.deletionBefore) {
    await updateState((draft) => {
      draft.deletionAfter = itemCount;
    });
    await queueStatus({ key: 'deletion_after_observed', value: true, ts, observedItemCount: itemCount });
  }
}

/* -- UI state view --------------------------------------------------------- */

async function buildUiState() {
  const state = await getState();
  return {
    consentRecorded: state.consentRecorded,
    enrolled: isEnrolled(state),
    joinCode: state.joinCode,
    giftLink: state.giftLink,
    currentStepId: state.currentStepId,
    configurePhase: state.configurePhase,
    redemptionComplete: state.redemptionComplete,
    exportMetadata: state.exportMetadata,
    deletionBefore: state.deletionBefore,
    deletionAfter: state.deletionAfter,
    endlineDone: state.endlineDone,
    withdrawn: state.withdrawn,
    lastErrorStep: state.lastErrorStep,
  };
}

/* -- Lifecycle ------------------------------------------------------------- */

chrome.runtime.onInstalled.addListener((details) => {
  void (async () => {
    chrome.alarms.create(SYNC_ALARM, { periodInMinutes: 1 });
    chrome.alarms.create(CONFIG_ALARM, { periodInMinutes: 60 });
    if (details.reason === 'install') {
      // First run: open onboarding so the consent gate is the first thing seen.
      await chrome.tabs.create({ url: chrome.runtime.getURL('onboarding.html') });
    }
  })();
});

chrome.runtime.onStartup.addListener(() => {
  void refreshConfig();
});

chrome.alarms.onAlarm.addListener((alarm) => {
  void (async () => {
    if (alarm.name === SYNC_ALARM) await flush(Date.now());
    if (alarm.name === CONFIG_ALARM) await refreshConfig();
  })();
});
