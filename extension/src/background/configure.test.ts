import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { FALLBACK_CONFIG, type RemoteConfig, type StatusUpdate } from '@switching-costs/shared';
import { runConfigurePhase } from './configure.ts';

/*
 * The blinding-critical property: the "Configuring your setup…" phase lasts
 * exactly D whether the underlying import finishes early, finishes late, or
 * never finishes. A phase whose duration depended on the work would leak the
 * arm through the progress bar.
 */

const DURATION = 25_000;

function configWith(mechanism: 'none' | 'dom'): RemoteConfig {
  return {
    ...FALLBACK_CONFIG,
    params: { ...FALLBACK_CONFIG.params, configuringPhaseMs: DURATION, importTimeoutMs: 20_000 },
    plans: { P_TEST: { importMechanism: mechanism } },
  };
}

let openedTabs = 0;
let closedTabs = 0;

beforeEach(() => {
  vi.useFakeTimers();
  openedTabs = 0;
  closedTabs = 0;
  // Minimal chrome surface for the configure phase.
  (globalThis as unknown as { chrome: unknown }).chrome = {
    tabs: {
      create: vi.fn(async () => {
        openedTabs += 1;
        return { id: 42 };
      }),
      remove: vi.fn(async () => {
        closedTabs += 1;
      }),
    },
    scripting: {
      // A DOM import that NEVER resolves — the worst case for phase-duration leakage.
      executeScript: vi.fn(() => new Promise(() => {})),
    },
  };
});

afterEach(() => {
  vi.useRealTimers();
  vi.restoreAllMocks();
});

async function measurePhase(mechanism: 'none' | 'dom'): Promise<{ ms: number; statuses: StatusUpdate[] }> {
  const statuses: StatusUpdate[] = [];
  const start = Date.now();

  // Capture the fake-clock reading at the exact moment the phase resolves,
  // rather than reading it after over-advancing timers (which would always
  // report the full advance and hide the property under test).
  let resolvedAt = -1;
  const promise = runConfigurePhase({
    planCode: 'P_TEST',
    exportText: 'irrelevant',
    config: configWith(mechanism),
    emitStatus: (u) => statuses.push(u),
    emitError: () => undefined,
  }).then((outcome) => {
    resolvedAt = Date.now() - start;
    return outcome;
  });

  await vi.advanceTimersByTimeAsync(DURATION + 2000);
  await promise;

  return { ms: resolvedAt, statuses };
}

describe('configure phase duration', () => {
  it('control (no import) ends at exactly D', async () => {
    const { ms } = await measurePhase('none');
    expect(ms).toBeGreaterThanOrEqual(DURATION);
    expect(ms).toBeLessThan(DURATION + 1000);
  });

  it('portability with a hung import STILL ends at ~D, not later', async () => {
    // This is the whole point: a slow/hung import must be abandoned, not waited on.
    const { ms } = await measurePhase('dom');
    expect(ms).toBeGreaterThanOrEqual(DURATION);
    expect(ms).toBeLessThan(DURATION + 1500);
  });

  it('opens and closes a tab in BOTH arms, so the tab is not an arm tell', async () => {
    await measurePhase('none');
    expect(openedTabs).toBe(1);
    expect(closedTabs).toBe(1);

    openedTabs = 0;
    closedTabs = 0;
    await measurePhase('dom');
    expect(openedTabs).toBe(1);
    expect(closedTabs).toBe(1);
  });

  it('emits the same status keys for both arms (only the silent import_success value differs)', async () => {
    const control = (await measurePhase('none')).statuses.map((s) => s.key);
    const portability = (await measurePhase('dom')).statuses.map((s) => s.key);
    expect(control).toEqual(portability);
    expect(control).toContain('configure_started');
    expect(control).toContain('configure_complete');
    expect(control).toContain('import_success');
  });
});
