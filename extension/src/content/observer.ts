/*
 * ============================================================================
 *  SHARED CONTENT-SCRIPT OBSERVATION UTILITIES
 * ============================================================================
 *
 *  Used by BOTH platform content scripts. The functions here are strictly
 *  observational — they read the page and detect that the participant did
 *  something. Nothing in this file clicks, types, or submits. On the ChatGPT
 *  side that is a hard constraint (no automation); on the Claude side the
 *  automation lives elsewhere (the injected import function), never here.
 *
 *  Selector chains come from hot-config so drift is patchable server-side. A
 *  full miss reports the failing key so the team can see it happen.
 */

import type { Platform } from '@switching-costs/shared';

export type SelectorChains = Record<string, string[]>;

/** First element matching any selector in the chain. */
export function firstMatch(chain: string[] | undefined): Element | null {
  for (const selector of chain ?? []) {
    try {
      const element = document.querySelector(selector);
      if (element) return element;
    } catch {
      /* malformed selector in a hot-config chain; skip to the next */
    }
  }
  return null;
}

export function matchesAny(element: Element, chain: string[] | undefined): boolean {
  for (const selector of chain ?? []) {
    try {
      if (element.matches(selector) || element.closest(selector)) return true;
    } catch {
      /* skip malformed */
    }
  }
  return false;
}

export function countMatches(chain: string[] | undefined): number {
  for (const selector of chain ?? []) {
    try {
      const found = document.querySelectorAll(selector);
      if (found.length > 0) return found.length;
    } catch {
      /* skip malformed */
    }
  }
  return 0;
}

/**
 * Read the current composer text WITHOUT mutating anything. Handles both
 * contenteditable (ProseMirror) and textarea composers. This is the one place
 * text is read from the page, and it is read at submit time only.
 */
export function readComposerText(chain: string[] | undefined): string {
  const element = firstMatch(chain);
  if (!element) return '';
  if (element instanceof HTMLTextAreaElement || element instanceof HTMLInputElement) {
    return element.value;
  }
  // contenteditable
  return (element as HTMLElement).innerText ?? '';
}

export interface SubmitDetectorOptions {
  platform: Platform;
  getChains: () => SelectorChains;
  /** Called with the composer text at the moment of submission. Text is ephemeral. */
  onSubmit: (text: string) => void;
  /** Called when a selector chain matches nothing, so drift is visible. */
  onSelectorMiss: (selectorKey: string) => void;
}

/**
 * Detect the participant submitting a prompt, three independent ways, so a
 * single DOM change does not blind us:
 *   1. Enter key in the composer (without Shift).
 *   2. Click on the send button.
 *   3. A new user-message node appearing (MutationObserver fallback).
 *
 * All three are passive. We read the composer at submit and report the text;
 * we never trigger a submit ourselves.
 */
export function installSubmitDetector(options: SubmitDetectorOptions): () => void {
  let lastSubmitAt = 0;

  // De-dupe: the three signals often fire for one submission. A short window
  // collapses them into a single logged prompt.
  function emit(text: string): void {
    const now = Date.now();
    if (now - lastSubmitAt < 800) return;
    if (text.trim().length === 0) return;
    lastSubmitAt = now;
    options.onSubmit(text);
  }

  function onKeydown(event: KeyboardEvent): void {
    if (event.key !== 'Enter' || event.shiftKey || event.isComposing) return;
    const chains = options.getChains();
    const target = event.target as Element | null;
    if (!target || !matchesAny(target, chains.composer)) return;
    // Read BEFORE the page clears the composer on submit.
    const text = readComposerText(chains.composer);
    if (text) emit(text);
  }

  function onClick(event: MouseEvent): void {
    const chains = options.getChains();
    const target = event.target as Element | null;
    if (!target || !matchesAny(target, chains.submitButton)) return;
    const text = readComposerText(chains.composer);
    if (text) emit(text);
  }

  // Capture phase: read the composer before the framework's own handler wipes
  // it. This is why we can measure length at submit without storing anything.
  document.addEventListener('keydown', onKeydown, true);
  document.addEventListener('click', onClick, true);

  // Fallback: watch for new user-message bubbles. This cannot recover the text
  // (it is gone by the time the bubble renders), so it only fires when the
  // keydown/click paths missed — a belt-and-braces "activity happened" signal
  // that still needs text to classify. We read the (now usually empty)
  // composer; if empty, we skip rather than log an empty event.
  let known = 0;
  const observer = new MutationObserver(() => {
    const chains = options.getChains();
    const count = countMatches(chains.userMessage);
    if (count > known) {
      known = count;
      const text = readComposerText(chains.composer);
      if (text) emit(text);
    }
  });

  const rootChain = options.getChains().conversationRoot;
  const root = firstMatch(rootChain) ?? document.body;
  if (!firstMatch(rootChain)) options.onSelectorMiss('conversationRoot');
  observer.observe(root, { childList: true, subtree: true });

  return () => {
    document.removeEventListener('keydown', onKeydown, true);
    document.removeEventListener('click', onClick, true);
    observer.disconnect();
  };
}

/** The current conversation identity. Changing it resets the rolling window. */
export function conversationKey(): string {
  return location.pathname;
}
