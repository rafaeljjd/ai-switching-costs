/*
 * ============================================================================
 *  CHATGPT CONTENT SCRIPT — PASSIVE OBSERVATION ONLY
 * ============================================================================
 *
 *  Read constraint #3 before editing. On ChatGPT the extension is a passive
 *  observer of the participant's OWN activity. It may:
 *    - read the composer at submit to measure length and classify,
 *    - count visible memory/history items for the deletion-compliance step.
 *
 *  It may NOT, ever:
 *    - submit a prompt,
 *    - click send,
 *    - inject a message,
 *    - scrape or act on ChatGPT's responses,
 *    - delete memory or history on the participant's behalf.
 *
 *  Everything below is read-only. The submit detector in observer.ts listens;
 *  it never dispatches. If you are about to add a `.click()` or a value setter
 *  in this file or anything it calls on the ChatGPT side, stop — that is the
 *  one thing this half of the study must not do.
 */

import type { RemoteConfig } from '@switching-costs/shared';
import { startContent, watchPageState } from './shared-content.ts';
import { countMatches, firstMatch } from './observer.ts';

startContent('chatgpt', (config: RemoteConfig) => config.selectors.chatgpt);

let lastChains: RemoteConfig['selectors']['chatgpt'] | null = null;

chrome.runtime
  .sendMessage({ type: 'GET_CONFIG' })
  .then((response: { config?: RemoteConfig } | undefined) => {
    if (response?.config) lastChains = response.config.selectors.chatgpt;
  })
  .catch(() => undefined);

chrome.runtime.onMessage.addListener((message: { type: string; config?: RemoteConfig }) => {
  if (message.type === 'CONFIG_UPDATED' && message.config) {
    lastChains = message.config.selectors.chatgpt;
  }
  return false;
});

watchPageState('chatgpt', () => {
  if (!lastChains) return {};
  const loggedIn = Boolean(firstMatch(lastChains.loggedInMarker));
  // Counts for the deletion-compliance step. The participant does the deleting;
  // we only observe how many items are present before and after.
  const memoryItemCount = countMatches(lastChains.memoryItems);
  const historyItemCount = countMatches(lastChains.historyList);
  return { loggedIn, memoryItemCount, historyItemCount };
});
