/*
 * Common content-script bootstrap for both platforms.
 *
 * Holds the current config (refreshed by the service worker), wires the submit
 * detector, and forwards prompts. The forwarded text is ephemeral: it goes to
 * the service worker in a message and this side keeps no reference.
 */

import type { Platform, RemoteConfig } from '@switching-costs/shared';
import { conversationKey, installSubmitDetector, type SelectorChains } from './observer.ts';

export interface ContentController {
  updateConfig(config: RemoteConfig | null, enabled: boolean): void;
  teardown(): void;
}

export function startContent(
  platform: Platform,
  getPlatformChains: (config: RemoteConfig) => SelectorChains,
): ContentController {
  let config: RemoteConfig | null = null;
  let enabled = false;
  let detach: (() => void) | null = null;

  function chains(): SelectorChains {
    return config ? getPlatformChains(config) : {};
  }

  function reportSelectorMiss(selectorKey: string): void {
    chrome.runtime.sendMessage({ type: 'SELECTOR_MISS', platform, selectorKey, ts: Date.now() }).catch(() => undefined);
  }

  function ensureDetector(): void {
    if (detach || !enabled || !config) return;
    detach = installSubmitDetector({
      platform,
      getChains: chains,
      onSubmit: (text) => {
        // Fire-and-forget. The text lives only in this message; we do not await
        // a result that would keep it in a closure.
        chrome.runtime
          .sendMessage({
            type: 'PROMPT_SUBMITTED',
            platform,
            text,
            conversationKey: conversationKey(),
            ts: Date.now(),
          })
          .catch(() => undefined);
      },
      onSelectorMiss: reportSelectorMiss,
    });
  }

  function updateConfig(next: RemoteConfig | null, isEnabled: boolean): void {
    config = next;
    enabled = isEnabled;
    if (!enabled && detach) {
      detach();
      detach = null;
      return;
    }
    ensureDetector();
  }

  // Ask the worker for the current config on load.
  chrome.runtime.sendMessage({ type: 'GET_CONFIG' }).then((response: { config?: RemoteConfig; enabled?: boolean } | undefined) => {
    if (response?.config) updateConfig(response.config, Boolean(response.enabled));
  }).catch(() => undefined);

  chrome.runtime.onMessage.addListener((message: { type: string; config?: RemoteConfig; enabled?: boolean }) => {
    if (message.type === 'CONFIG_UPDATED') {
      updateConfig(message.config ?? null, Boolean(message.enabled));
    }
    return false;
  });

  return {
    updateConfig,
    teardown: () => {
      detach?.();
      detach = null;
    },
  };
}

/** Poll a logged-in / paid marker and report state transitions. Observation only. */
export function watchPageState(
  platform: Platform,
  read: () => { loggedIn?: boolean; paidPlan?: boolean; memoryItemCount?: number; historyItemCount?: number },
): void {
  let lastSerialized = '';

  function tick(): void {
    const state = read();
    const serialized = JSON.stringify(state);
    if (serialized !== lastSerialized) {
      lastSerialized = serialized;
      chrome.runtime
        .sendMessage({ type: 'PAGE_STATE', platform, ...state, ts: Date.now() })
        .catch(() => undefined);
    }
  }

  tick();
  setInterval(tick, 4000);
}
