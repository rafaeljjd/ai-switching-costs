import type { FastifyInstance } from 'fastify';
import { z } from 'zod';
import { adminAuth } from '../auth.ts';
import type { Store } from '../db/store.ts';
import type { SqliteStore } from '../db/sqlite-store.ts';

export interface AdminDeps {
  store: Store;
  adminToken: string;
  countBackups: () => number;
}

const giftLinksSchema = z
  .object({
    urls: z.array(z.string().url().max(512)).min(1).max(5000),
  })
  .strict();

export async function registerAdminRoutes(app: FastifyInstance, deps: AdminDeps): Promise<void> {
  const { store, adminToken, countBackups } = deps;
  const authenticate = adminAuth(adminToken);

  /**
   * The assignment table. This is the join the analysis needs: join code (which
   * the participant pasted into Qualtrics) to arm. It lives behind the admin
   * token and is never exposed to any participant-facing route.
   */
  app.get('/admin/assignments', { preHandler: authenticate }, async (request, reply) => {
    const rows = store.listAssignments();
    const format = (request.query as { format?: string } | undefined)?.format;

    if (format === 'csv') {
      const header = 'participant_id,join_code,arm,created_at,withdrawn_at,gift_link';
      const body = rows
        .map((row) =>
          [
            row.participantId,
            row.joinCode,
            row.arm,
            row.createdAt,
            row.withdrawnAt ?? '',
            row.giftLink ?? '',
          ].join(','),
        )
        .join('\n');
      return reply.type('text/csv').send(`${header}\n${body}\n`);
    }

    return reply.send({ assignments: rows, count: rows.length });
  });

  /** Bulk-load the per-participant claude.ai/gift/redeem links. Idempotent. */
  app.post('/admin/gift-links', { preHandler: authenticate }, async (request, reply) => {
    const body = giftLinksSchema.parse(request.body);
    const result = store.addGiftLinks(body.urls, Date.now());
    return reply.send({ ...result, unassigned: store.countUnassignedGiftLinks() });
  });

  app.get('/admin/gift-links/status', { preHandler: authenticate }, async (_request, reply) =>
    reply.send({ unassigned: store.countUnassignedGiftLinks() }),
  );

  /**
   * Selector drift dashboard. A rising count on one key means that platform
   * changed its DOM and logging is degrading right now — fix the chain in
   * config/remote-config.json and bump the version.
   */
  app.get('/admin/selector-misses', { preHandler: authenticate }, async (request, reply) => {
    const sinceRaw = (request.query as { sinceHours?: string } | undefined)?.sinceHours;
    const sinceHours = Number(sinceRaw ?? 24);
    const cutoff = Date.now() - sinceHours * 60 * 60 * 1000;

    const db = (store as SqliteStore).db;
    const rows = db
      .prepare(
        `SELECT platform, selector_key, COUNT(*) AS hits, COUNT(DISTINCT participant_id) AS participants,
                MAX(ts) AS last_seen
           FROM errors
          WHERE code = 'selector_miss' AND ts >= ?
          GROUP BY platform, selector_key
          ORDER BY hits DESC`,
      )
      .all(cutoff);

    return reply.send({ sinceHours, misses: rows });
  });

  /** Per-participant operational summary: where did this run break? */
  app.get('/admin/participants/:id/summary', { preHandler: authenticate }, async (request, reply) => {
    const { id } = request.params as { id: string };
    const participant = store.getParticipantById(id);
    if (!participant) return reply.code(404).send({ error: 'not_found', message: 'No such participant.' });

    const db = (store as SqliteStore).db;
    const statuses = db.prepare('SELECT key, value, ts FROM status_flags WHERE participant_id = ?').all(id);
    const errors = db
      .prepare('SELECT step, code, selector_key, platform, ts, detail FROM errors WHERE participant_id = ? ORDER BY ts DESC LIMIT 100')
      .all(id);
    const eventCounts = db
      .prepare('SELECT platform, COUNT(*) AS n FROM usage_events WHERE participant_id = ? GROUP BY platform')
      .all(id);

    return reply.send({
      participant: {
        id: participant.id,
        joinCode: participant.joinCode,
        arm: participant.arm,
        currentStepId: participant.currentStepId,
        createdAt: participant.createdAt,
      },
      statuses,
      errors,
      eventCounts,
      exportMetadata: store.getExportMetadata(id),
    });
  });

  /** Admin-initiated withdrawal, for requests that arrive by email rather than in the popup. */
  app.post('/admin/participants/:id/withdraw', { preHandler: authenticate }, async (request, reply) => {
    const { id } = request.params as { id: string };
    if (!store.getParticipantById(id)) {
      return reply.code(404).send({ error: 'not_found', message: 'No such participant.' });
    }
    const result = store.withdraw(id, Date.now(), 'admin', countBackups());
    return reply.send(result);
  });

  /** Erasure requests still outstanding because backups have not been purged. */
  app.get('/admin/pending-backup-purges', { preHandler: authenticate }, async (_request, reply) =>
    reply.send({ pending: store.listPendingBackupPurges() }),
  );
}
