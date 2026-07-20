/*
 * ============================================================================
 *  THE "CONFIGURING YOUR SETUP…" PHASE — the load-bearing blinding boundary
 * ============================================================================
 *
 *  Read §5 and §9 of the brief before touching this file.
 *
 *  Requirement, restated so it cannot be missed: this phase must be
 *  indistinguishable between arms. Same words, same animation, same DURATION,
 *  same visible browser behaviour. The control arm does nothing underneath; the
 *  portability arm imports memory. A participant must not be able to tell which
 *  they are, and neither must anyone watching their screen.
 *
 *  Two design decisions enforce that, and both are easy to get wrong:
 *
 *  1. THE PHASE ENDS AT EXACTLY D, REGARDLESS OF THE WORK.
 *     The naive `Promise.all([delay(D), work])` is WRONG: if the import
 *     overruns D, the phase runs long for the treatment arm only, and the
 *     duration leaks the arm. Here the phase timer is authoritative. Import is
 *     given a timeout strictly less than D; if it is still running at D, it is
 *     ABANDONED (aborted) and the phase ends anyway. import_success is recorded
 *     false/pending, silently.
 *
 *  2. BOTH ARMS OPEN AND CLOSE A CLAUDE TAB ON THE SAME SCHEDULE.
 *     Automating the import necessarily opens a visible claude.ai tab. If only
 *     the treatment arm did that, the tab itself would leak the arm. So the
 *     control arm opens the same tab at the same moment and closes it at the
 *     same moment; it simply does not inject anything into it. MV3 offers no
 *     hidden context that can host cross-origin claude.ai, so an identical
 *     visible tab is the blinding-preserving option.
 *
 *  Errors here NEVER surface. No toast, no retry prompt, no UI change. They go
 *  to error telemetry only. A visible error on one arm is an arm leak.
 */

import type { RemoteConfig } from '@switching-costs/shared';
import { makeImportMechanism } from './import-mechanism.ts';
import type { ErrorReport, StatusUpdate } from '@switching-costs/shared';

export interface ConfigureInput {
  /** Opaque plan code from the configure step. Resolved to a mechanism; the arm is never named. */
  planCode: string;
  /** EPHEMERAL export text. Released by the caller immediately after this resolves. */
  exportText: string;
  config: RemoteConfig;
  /** Emits status/error telemetry without knowing anything about arms. */
  emitStatus: (update: StatusUpdate) => void;
  emitError: (report: ErrorReport) => void;
}

export interface ConfigureOutcome {
  /** For telemetry only. Never shown to the participant. */
  importSuccess: boolean;
  importPending: boolean;
}

const CLAUDE_HOME = 'https://claude.ai/new';

function delay(ms: number, signal: AbortSignal): Promise<void> {
  return new Promise((resolve) => {
    const timer = setTimeout(resolve, ms);
    signal.addEventListener('abort', () => {
      clearTimeout(timer);
      resolve();
    });
  });
}

async function openClaudeTab(): Promise<number | null> {
  try {
    // Not focused: a stolen focus is itself a visible difference, and here it
    // would only ever be triggered by one arm's work. active:false keeps the
    // tab identical to the control arm's.
    const tab = await chrome.tabs.create({ url: CLAUDE_HOME, active: false });
    return tab.id ?? null;
  } catch {
    return null;
  }
}

async function closeTab(tabId: number | null): Promise<void> {
  if (tabId === null) return;
  try {
    await chrome.tabs.remove(tabId);
  } catch {
    /* already gone */
  }
}

/**
 * Run the blinded phase. Resolves after EXACTLY `configuringPhaseMs`, whatever
 * happened underneath. The caller shows the identical progress UI for the same
 * duration and reads nothing from the outcome except the two silent flags.
 */
export async function runConfigurePhase(input: ConfigureInput): Promise<ConfigureOutcome> {
  const { params, plans } = input.config;
  const durationMs = params.configuringPhaseMs;
  const now = Date.now();

  input.emitStatus({ key: 'configure_started', value: true, ts: now });

  // Resolve the plan without ever learning the arm. An unknown code degrades to
  // no-op, which is the blinding-safe failure: it looks exactly like control.
  const mechanismName = plans[input.planCode]?.importMechanism ?? 'none';
  const mechanism = makeImportMechanism(mechanismName);

  // Both arms open a tab. Both arms close it. The only difference is whether we
  // inject into it, and injection produces no visible artefact the control arm
  // lacks (both simply show claude.ai loading in a background tab).
  const claudeTabId = await openClaudeTab();

  const importController = new AbortController();
  let importSuccess = false;
  let importPending = false;
  let importSettled = false;

  // Import runs in the background. It is NOT awaited by the phase timer; the
  // timer is authoritative. This is the crux of decision #1.
  const importWork = (async () => {
    if (mechanismName === 'none' || claudeTabId === null) {
      importSuccess = mechanismName === 'none';
      importSettled = true;
      return;
    }
    try {
      const result = await mechanism.run({
        text: input.exportText,
        config: input.config,
        timeoutMs: params.importTimeoutMs,
        claudeTabId,
        signal: importController.signal,
      });
      importSuccess = result.success;
      importSettled = true;
      if (!result.success) {
        input.emitError({ step: 'import', code: 'unexpected_page_state', ts: Date.now(), detail: result.detail });
      }
    } catch (error) {
      importSettled = true;
      input.emitError({ step: 'import', code: 'unknown', ts: Date.now(), detail: String(error).slice(0, 60) });
    }
  })();

  // The phase lasts exactly D. Nothing about the work can extend or shorten it.
  await delay(durationMs, new AbortController().signal);

  // Time is up. If import has not settled, abandon it — a long-running import
  // must never hold the phase open past D on the treatment arm.
  if (!importSettled) {
    importPending = true;
    importController.abort();
  }

  // Give the abort a beat, then tear down. Both arms close the tab here.
  await Promise.race([importWork, delay(500, new AbortController().signal)]);
  await closeTab(claudeTabId);

  input.emitStatus({ key: 'configure_complete', value: true, ts: Date.now() });
  // Recorded for the treatment arm; never surfaced to the participant.
  input.emitStatus({ key: 'import_success', value: importSuccess, ts: Date.now() });

  return { importSuccess, importPending };
}
