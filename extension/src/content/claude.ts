/*
 * ============================================================================
 *  CLAUDE CONTENT SCRIPT
 * ============================================================================
 *
 *  Two jobs on claude.ai:
 *   1. Log the participant's own prompts (measure length, classify, discard).
 *   2. Detect authenticated + paid state, so redemption timing is captured.
 *
 *  This is the platform the extension MAY automate — but not from here. The
 *  import automation is injected by the service worker into the configure-phase
 *  tab (see background/import-mechanism.ts). This content script only observes.
 */

import type { RemoteConfig } from '@switching-costs/shared';
import { startContent, watchPageState } from './shared-content.ts';
import { countMatches, firstMatch } from './observer.ts';

startContent('claude', (config: RemoteConfig) => config.selectors.claude);

let lastChains: RemoteConfig['selectors']['claude'] | null = null;

chrome.runtime
  .sendMessage({ type: 'GET_CONFIG' })
  .then((response: { config?: RemoteConfig } | undefined) => {
    if (response?.config) lastChains = response.config.selectors.claude;
  })
  .catch(() => undefined);

chrome.runtime.onMessage.addListener((message: { type: string; config?: RemoteConfig }) => {
  if (message.type === 'CONFIG_UPDATED' && message.config) {
    lastChains = message.config.selectors.claude;
  }
  return false;
});

watchPageState('claude', () => {
  if (!lastChains) return {};
  const loggedIn = Boolean(firstMatch(lastChains.loggedInMarker));
  const paidPlan = Boolean(firstMatch(lastChains.paidPlanMarker));
  // memoryItems count is used at endline verification (participant-initiated).
  const memoryItemCount = countMatches(lastChains.memoryItems);
  return { loggedIn, paidPlan, memoryItemCount };
});
