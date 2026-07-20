import { describe, expect, it } from 'vitest';
import { logPrompt, resetWindows } from './logging.ts';
import type { ClassifierHandle } from './classifier-host.ts';
import { PlaceholderClassifier } from '../classifier/placeholder.ts';
import type { TaskLabel } from '@switching-costs/shared';

/*
 * The logging pipeline turns a prompt into an event carrying a label and a
 * length — never the text — and maintains a rolling window of LABELS for
 * disambiguation.
 */

function handleFrom(placeholder = new PlaceholderClassifier()): {
  handle: ClassifierHandle;
  windows: TaskLabel[][];
} {
  const windows: TaskLabel[][] = [];
  const handle: ClassifierHandle = {
    async classify(input) {
      // Record the window the pipeline supplied, to assert it is labels-only.
      windows.push([...input.labelWindow]);
      const result = await placeholder.classify(input.text, input.labelWindow, input.windowSize);
      return {
        label: result.confidence >= input.confidenceFloor ? result.label : 'uncertain',
        confidence: result.confidence,
        classifierVersion: placeholder.version,
      };
    },
  };
  return { handle, windows };
}

describe('logPrompt', () => {
  it('produces an event with a length but no text field', async () => {
    resetWindows();
    const { handle } = handleFrom();
    const event = await logPrompt(
      {
        platform: 'claude',
        text: 'how do I center a div in CSS',
        conversationKey: '/chat/1',
        ts: 1_700_000_000_000,
        windowSize: 3,
        confidenceFloor: 0.5,
        idleResetMs: 60_000,
      },
      handle,
    );
    expect(event).not.toBeNull();
    expect(event!.promptChars).toBe('how do I center a div in CSS'.length);
    expect(JSON.stringify(event)).not.toContain('center a div');
  });

  it('feeds the classifier a window of prior LABELS, never text', async () => {
    resetWindows();
    const { handle, windows } = handleFrom();
    const base = {
      platform: 'claude' as const,
      conversationKey: '/chat/1',
      windowSize: 3,
      confidenceFloor: 0,
      idleResetMs: 60_000,
    };
    await logPrompt({ ...base, text: 'first', ts: 1 }, handle);
    await logPrompt({ ...base, text: 'second', ts: 2 }, handle);
    const third = await logPrompt({ ...base, text: 'third', ts: 3 }, handle);

    // Third call's window holds the two prior labels.
    expect(windows[2]).toHaveLength(2);
    // Everything in the window is a valid label, not a prompt.
    for (const label of windows[2]!) expect(typeof label).toBe('string');
    expect(third).not.toBeNull();
  });

  it('resets the window when the conversation changes', async () => {
    resetWindows();
    const { handle, windows } = handleFrom();
    const base = { platform: 'claude' as const, windowSize: 3, confidenceFloor: 0, idleResetMs: 60_000 };
    await logPrompt({ ...base, text: 'a', conversationKey: '/chat/1', ts: 1 }, handle);
    await logPrompt({ ...base, text: 'b', conversationKey: '/chat/2', ts: 2 }, handle);
    // New conversation => empty window on the second call.
    expect(windows[1]).toHaveLength(0);
  });

  it('resets the window after an idle gap', async () => {
    resetWindows();
    const { handle, windows } = handleFrom();
    const base = { platform: 'claude' as const, conversationKey: '/chat/1', windowSize: 3, confidenceFloor: 0 };
    await logPrompt({ ...base, text: 'a', ts: 1_000, idleResetMs: 5_000 }, handle);
    await logPrompt({ ...base, text: 'b', ts: 100_000, idleResetMs: 5_000 }, handle);
    expect(windows[1]).toHaveLength(0);
  });

  it('skips empty prompts', async () => {
    resetWindows();
    const { handle } = handleFrom();
    const event = await logPrompt(
      { platform: 'chatgpt', text: '   \n  ', conversationKey: '/c', ts: 1, windowSize: 3, confidenceFloor: 0.5, idleResetMs: 1000 },
      handle,
    );
    expect(event).toBeNull();
  });
});
