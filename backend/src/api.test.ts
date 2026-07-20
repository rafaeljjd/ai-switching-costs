import { afterEach, beforeEach, describe, expect, it } from 'vitest';
import type { FastifyInstance } from 'fastify';
import { buildApp } from './app.ts';
import { SqliteStore } from './db/sqlite-store.ts';
import { ConfigService } from './config-service.ts';
import { makeBlock } from './randomization.ts';

const ADMIN_TOKEN = 'test-admin-token';

let app: FastifyInstance;
let store: SqliteStore;

async function enroll(): Promise<{ token: string; joinCode: string; participantId: string }> {
  const response = await app.inject({
    method: 'POST',
    url: '/v1/enroll',
    payload: { consentVersion: 'v1-placeholder', consentedAt: 1_700_000_000_000, extensionVersion: '0.1.0' },
  });
  expect(response.statusCode).toBe(201);
  return response.json();
}

beforeEach(async () => {
  store = new SqliteStore(':memory:', 4);
  store.addGiftLinks(
    Array.from({ length: 50 }, (_, i) => `https://claude.ai/gift/redeem?code=TEST-${i}`),
    Date.now(),
  );
  app = await buildApp({
    store,
    // Nonexistent path => bundled fallback config, which is what we want here.
    configService: new ConfigService('/nonexistent/remote-config.json'),
    adminToken: ADMIN_TOKEN,
    allowedOrigins: [],
    countBackups: () => 2,
    logLevel: 'silent',
  });
});

afterEach(async () => {
  await app.close();
  store.close();
});

describe('enrollment', () => {
  it('issues an opaque join code and never reveals the arm', async () => {
    const body = await enroll();

    expect(body.joinCode).toMatch(/^[ABCDEFGHJKMNPQRSTUVWXYZ23456789]{8}$/);
    // The response is the one place an arm could plausibly leak. It must not.
    expect(JSON.stringify(body)).not.toMatch(/control|portability|arm/i);
  });

  it('assigns a unique gift link per participant', async () => {
    const first = await app.inject({
      method: 'POST',
      url: '/v1/enroll',
      payload: { consentVersion: 'v1', consentedAt: 1, extensionVersion: '0.1.0' },
    });
    const second = await app.inject({
      method: 'POST',
      url: '/v1/enroll',
      payload: { consentVersion: 'v1', consentedAt: 1, extensionVersion: '0.1.0' },
    });
    expect(first.json().giftLink).not.toBe(second.json().giftLink);
  });

  it('refuses to enroll when the gift-link pool is dry', async () => {
    const empty = new SqliteStore(':memory:', 4);
    const emptyApp = await buildApp({
      store: empty,
      configService: new ConfigService('/nonexistent/remote-config.json'),
      adminToken: ADMIN_TOKEN,
      allowedOrigins: [],
      countBackups: () => 0,
      logLevel: 'silent',
    });

    const response = await emptyApp.inject({
      method: 'POST',
      url: '/v1/enroll',
      payload: { consentVersion: 'v1', consentedAt: 1, extensionVersion: '0.1.0' },
    });
    // Enrolling someone we cannot pay is worse than turning them away.
    expect(response.statusCode).toBe(503);
    expect(response.json().error).toBe('no_gift_links');

    await emptyApp.close();
    empty.close();
  });
});

describe('randomization', () => {
  it('balances arms within every block', () => {
    for (let i = 0; i < 200; i += 1) {
      const block = makeBlock(4);
      expect(block.filter((arm) => arm === 'control')).toHaveLength(2);
      expect(block.filter((arm) => arm === 'portability')).toHaveLength(2);
    }
  });

  it('rejects a block size that cannot be balanced', () => {
    expect(() => makeBlock(3)).toThrow(/divisible/);
  });

  it('keeps the two arms balanced across enrollments', async () => {
    for (let i = 0; i < 8; i += 1) await enroll();
    const arms = store.listAssignments().map((row) => row.arm);
    expect(arms.filter((arm) => arm === 'control')).toHaveLength(4);
    expect(arms.filter((arm) => arm === 'portability')).toHaveLength(4);
  });
});

describe('step program', () => {
  it('returns the same steps, in the same order, whatever the arm', async () => {
    const programs: string[] = [];
    for (let i = 0; i < 6; i += 1) {
      const { token } = await enroll();
      const response = await app.inject({
        method: 'GET',
        url: '/v1/next-step',
        headers: { authorization: `Bearer ${token}` },
      });
      const program = response.json();
      programs.push(JSON.stringify(program.steps.map((step: { kind: string }) => step.kind)));
    }
    // If any arm skipped or reordered a step, the participant could tell.
    expect(new Set(programs).size).toBe(1);
  });

  it('gives every participant the same configure duration', async () => {
    const durations = new Set<number>();
    for (let i = 0; i < 6; i += 1) {
      const { token } = await enroll();
      const program = (
        await app.inject({ method: 'GET', url: '/v1/next-step', headers: { authorization: `Bearer ${token}` } })
      ).json();
      const configure = program.steps.find((step: { kind: string }) => step.kind === 'configure');
      durations.add(configure.durationMs);
    }
    // A per-arm duration would leak the arm through the progress bar.
    expect(durations.size).toBe(1);
  });

  it('never names an arm in the program', async () => {
    const { token } = await enroll();
    const raw = (
      await app.inject({ method: 'GET', url: '/v1/next-step', headers: { authorization: `Bearer ${token}` } })
    ).body;
    expect(raw).not.toMatch(/control|portability/i);
  });

  it('advances only from the step the participant is actually on', async () => {
    const { token } = await enroll();
    const auth = { authorization: `Bearer ${token}` };

    await app.inject({
      method: 'POST',
      url: '/v1/steps/complete',
      headers: auth,
      payload: { stepId: 'show_join_code', ts: 1, success: true },
    });
    // A duplicate POST for an already-completed step must not skip ahead.
    const after = await app.inject({
      method: 'POST',
      url: '/v1/steps/complete',
      headers: auth,
      payload: { stepId: 'show_join_code', ts: 2, success: true },
    });
    expect(after.json().currentStepId).toBe('redeem');
  });
});

describe('telemetry', () => {
  const event = {
    eventId: 'e1',
    platform: 'claude',
    ts: 1_700_000_000_000,
    label: 'coding',
    confidence: 0.91,
    promptChars: 40,
    promptTokensApprox: 10,
    windowSize: 3,
    sessionId: 's1',
    classifierVersion: 'placeholder-1',
    contractVersion: '1.0.0',
    taxonomyVersion: 'provisional-0',
  };

  it('accepts a clean batch and is idempotent on retry', async () => {
    const { token } = await enroll();
    const auth = { authorization: `Bearer ${token}` };
    const payload = { sentAt: 1, extensionVersion: '0.1.0', events: [event], statuses: [], errors: [] };

    const first = await app.inject({ method: 'POST', url: '/v1/telemetry', headers: auth, payload });
    expect(first.json().accepted.events).toBe(1);

    // Offline queues retry. A retried batch must not double-count prompts.
    const second = await app.inject({ method: 'POST', url: '/v1/telemetry', headers: auth, payload });
    expect(second.json().accepted.events).toBe(0);
  });

  it('rejects a batch carrying prompt text', async () => {
    const { token } = await enroll();
    const response = await app.inject({
      method: 'POST',
      url: '/v1/telemetry',
      headers: { authorization: `Bearer ${token}` },
      payload: {
        sentAt: 1,
        extensionVersion: '0.1.0',
        events: [{ ...event, promptText: 'how do I center a div' }],
        statuses: [],
        errors: [],
      },
    });
    // Even a compromised client cannot get text past this.
    expect(response.statusCode).toBe(400);
  });

  it('rejects an unauthenticated batch', async () => {
    const response = await app.inject({
      method: 'POST',
      url: '/v1/telemetry',
      payload: { sentAt: 1, extensionVersion: '0.1.0', events: [], statuses: [], errors: [] },
    });
    expect(response.statusCode).toBe(401);
  });

  it('stores export metadata as counts only', async () => {
    const { token, participantId } = await enroll();
    await app.inject({
      method: 'POST',
      url: '/v1/status',
      headers: { authorization: `Bearer ${token}` },
      payload: {
        updates: [
          {
            key: 'export_captured',
            value: true,
            ts: 1,
            exportMetadata: {
              itemCount: 12,
              wordCount: 340,
              charCount: 1980,
              categoriesPresent: ['identity', 'projects'],
              itemsByCategory: { identity: 5, projects: 7 },
              capturedAt: 1,
            },
          },
        ],
      },
    });

    const metadata = store.getExportMetadata(participantId);
    expect(metadata?.itemCount).toBe(12);
    expect(JSON.stringify(metadata)).not.toMatch(/[a-z]{40,}/);
  });
});

describe('withdrawal', () => {
  it('purges every row and records the outstanding backup purge', async () => {
    const { token, participantId } = await enroll();
    const auth = { authorization: `Bearer ${token}` };

    await app.inject({
      method: 'POST',
      url: '/v1/telemetry',
      headers: auth,
      payload: {
        sentAt: 1,
        extensionVersion: '0.1.0',
        events: [
          {
            eventId: 'e1',
            platform: 'chatgpt',
            ts: 1,
            label: 'coding',
            confidence: 0.9,
            promptChars: 10,
            promptTokensApprox: 3,
            windowSize: 0,
            sessionId: 's1',
            classifierVersion: 'placeholder-1',
            contractVersion: '1.0.0',
            taxonomyVersion: 'provisional-0',
          },
        ],
        statuses: [],
        errors: [],
      },
    });

    const response = await app.inject({
      method: 'POST',
      url: '/v1/withdraw',
      headers: auth,
      payload: { ts: 2, initiatedBy: 'participant' },
    });

    expect(response.json()).toEqual({ purged: true, pendingBackupPurge: 2 });
    expect(store.getParticipantById(participantId)).toBeNull();

    const rows = store.db
      .prepare('SELECT COUNT(*) AS n FROM usage_events WHERE participant_id = ?')
      .get(participantId) as { n: number };
    expect(rows.n).toBe(0);

    // The erasure is not complete until backups are purged too.
    expect(store.listPendingBackupPurges()).toHaveLength(1);

    // The token is dead immediately.
    const afterward = await app.inject({ method: 'GET', url: '/v1/next-step', headers: auth });
    expect(afterward.statusCode).toBe(401);
  });

  it('returns the gift link to the pool', async () => {
    const before = store.countUnassignedGiftLinks();
    const { token } = await enroll();
    expect(store.countUnassignedGiftLinks()).toBe(before - 1);

    await app.inject({
      method: 'POST',
      url: '/v1/withdraw',
      headers: { authorization: `Bearer ${token}` },
      payload: { ts: 1, initiatedBy: 'participant' },
    });
    expect(store.countUnassignedGiftLinks()).toBe(before);
  });
});

describe('admin', () => {
  it('exposes the join-code-to-arm table only with the admin token', async () => {
    await enroll();

    const unauthorized = await app.inject({ method: 'GET', url: '/admin/assignments' });
    expect(unauthorized.statusCode).toBe(401);

    const authorized = await app.inject({
      method: 'GET',
      url: '/admin/assignments',
      headers: { 'x-admin-token': ADMIN_TOKEN },
    });
    expect(authorized.json().count).toBe(1);
    expect(['control', 'portability']).toContain(authorized.json().assignments[0].arm);
  });

  it('aggregates selector misses so drift is visible', async () => {
    const { token } = await enroll();
    await app.inject({
      method: 'POST',
      url: '/v1/errors',
      headers: { authorization: `Bearer ${token}` },
      payload: {
        errors: [
          { step: 'logging', code: 'selector_miss', selectorKey: 'composer', platform: 'chatgpt', ts: Date.now() },
          { step: 'logging', code: 'selector_miss', selectorKey: 'composer', platform: 'chatgpt', ts: Date.now() },
        ],
      },
    });

    const response = await app.inject({
      method: 'GET',
      url: '/admin/selector-misses',
      headers: { 'x-admin-token': ADMIN_TOKEN },
    });
    expect(response.json().misses[0]).toMatchObject({ selector_key: 'composer', hits: 2 });
  });
});
