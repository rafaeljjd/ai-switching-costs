/*
 * ============================================================================
 *  MEMORY IMPORT — one interface, swappable mechanisms
 * ============================================================================
 *
 *  The import moves the participant's ChatGPT memory into Claude. It is the
 *  only place the extension acts on a participant's behalf, and it is allowed
 *  to do so ONLY on Claude — never on ChatGPT (see the no-automation
 *  constraint).
 *
 *  Three mechanisms sit behind `ImportMechanism`:
 *    - none:     control. Does nothing. Present so the caller is arm-agnostic.
 *    - dom:      drives Claude's memory-import UI via hot-config selectors.
 *    - endpoint: calls a sanctioned Anthropic import endpoint IF one exists.
 *                OPEN ITEM — confirm with the team. Stubbed to fail cleanly.
 *
 *  The caller (configure.ts) picks a mechanism from the plan code without ever
 *  knowing which arm it corresponds to, and treats every mechanism identically:
 *  same UI, same timing, silent success, silent failure.
 */

import type { ImportMechanism as MechanismName, RemoteConfig } from '@switching-costs/shared';

export interface ImportContext {
  /** EPHEMERAL export text. Released by the caller the moment import returns. */
  text: string;
  config: RemoteConfig;
  /** Hard ceiling; always shorter than the blinded phase so import cannot outlast it. */
  timeoutMs: number;
  /** The claude.ai tab already opened for the (identically-timed) configure phase. */
  claudeTabId: number;
  signal: AbortSignal;
}

export interface ImportResult {
  success: boolean;
  /** Bounded reason for error telemetry. Never contains page text. */
  detail?: string;
}

export interface ImportMechanism {
  readonly name: MechanismName;
  run(context: ImportContext): Promise<ImportResult>;
}

/** Control. The participant's UI is identical to the treatment arm's; underneath, nothing happens. */
class NoopImport implements ImportMechanism {
  readonly name = 'none' as const;
  async run(): Promise<ImportResult> {
    return { success: true };
  }
}

/**
 * DOM-driven import. Runs in the ALREADY-OPEN claude.ai tab via an injected
 * function, walking the memory-import flow with hot-config selectors so the
 * team can patch it mid-study without a re-release.
 *
 * The injected function is deliberately dumb: find, type, click, look for
 * success. It reads no prompt text and returns only a boolean plus a short
 * reason code.
 */
class DomImport implements ImportMechanism {
  readonly name = 'dom' as const;

  async run(context: ImportContext): Promise<ImportResult> {
    const selectors = context.config.selectors.claude;

    try {
      const [injection] = await chrome.scripting.executeScript({
        target: { tabId: context.claudeTabId },
        args: [
          {
            text: context.text,
            selectors: {
              settingsEntry: selectors.settingsEntry,
              memorySection: selectors.memorySection,
              memoryImportEntry: selectors.memoryImportEntry,
              memoryImportInput: selectors.memoryImportInput,
              memoryImportSubmit: selectors.memoryImportSubmit,
              memoryImportSuccess: selectors.memoryImportSuccess,
            },
            timeoutMs: context.timeoutMs,
          },
        ],
        func: runDomImportInPage,
      });

      const result = injection?.result as ImportResult | undefined;
      return result ?? { success: false, detail: 'no_result' };
    } catch (error) {
      return { success: false, detail: String(error).slice(0, 60) };
    }
  }
}

/**
 * Sanctioned-endpoint import. If Anthropic exposes an official import API, it
 * goes here and DomImport is retired by flipping the mechanism in config — no
 * caller change. Until confirmed, this fails cleanly so it is never silently
 * selected.
 */
class EndpointImport implements ImportMechanism {
  readonly name = 'endpoint' as const;
  async run(): Promise<ImportResult> {
    return { success: false, detail: 'endpoint_not_configured' };
  }
}

export function makeImportMechanism(name: MechanismName): ImportMechanism {
  switch (name) {
    case 'none':
      return new NoopImport();
    case 'dom':
      return new DomImport();
    case 'endpoint':
      return new EndpointImport();
    default:
      return new NoopImport();
  }
}

/* -------------------------------------------------------------------------- */
/* Injected page function — runs in the claude.ai tab, not the worker.        */
/* Kept self-contained (no imports) because it is serialised into the page.   */
/* -------------------------------------------------------------------------- */

function runDomImportInPage(args: {
  text: string;
  selectors: Record<string, string[]>;
  timeoutMs: number;
}): Promise<{ success: boolean; detail?: string }> {
  const deadline = Date.now() + args.timeoutMs;

  function firstMatch(chain: string[] | undefined): Element | null {
    for (const selector of chain ?? []) {
      try {
        const element = document.querySelector(selector);
        if (element) return element;
      } catch {
        /* invalid selector in the chain; try the next */
      }
    }
    return null;
  }

  function waitFor(chain: string[] | undefined): Promise<Element | null> {
    return new Promise((resolve) => {
      const existing = firstMatch(chain);
      if (existing) return resolve(existing);
      const timer = setInterval(() => {
        const found = firstMatch(chain);
        if (found || Date.now() > deadline) {
          clearInterval(timer);
          resolve(found);
        }
      }, 250);
    });
  }

  async function go(): Promise<{ success: boolean; detail?: string }> {
    const entry = await waitFor(args.selectors.settingsEntry);
    (entry as HTMLElement | null)?.click();

    const section = await waitFor(args.selectors.memorySection);
    (section as HTMLElement | null)?.click();

    const importEntry = await waitFor(args.selectors.memoryImportEntry);
    if (!importEntry) return { success: false, detail: 'import_entry_missing' };
    (importEntry as HTMLElement).click();

    const input = await waitFor(args.selectors.memoryImportInput);
    if (!input) return { success: false, detail: 'import_input_missing' };

    // Set the value in a way React notices.
    const field = input as HTMLTextAreaElement;
    const setter = Object.getOwnPropertyDescriptor(
      window.HTMLTextAreaElement.prototype,
      'value',
    )?.set;
    setter?.call(field, args.text);
    field.dispatchEvent(new Event('input', { bubbles: true }));

    const submit = await waitFor(args.selectors.memoryImportSubmit);
    (submit as HTMLElement | null)?.click();

    const success = await waitFor(args.selectors.memoryImportSuccess);
    return success ? { success: true } : { success: false, detail: 'no_success_marker' };
  }

  return go().catch((error) => ({ success: false, detail: String(error).slice(0, 60) }));
}
