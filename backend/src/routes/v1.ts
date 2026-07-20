import type { FastifyInstance } from 'fastify';
import {
  completeStepRequestSchema,
  enrollRequestSchema,
  errorsRequestSchema,
  statusRequestSchema,
  validateTelemetryBatch,
  withdrawRequestSchema,
  type EnrollResponse,
} from '@switching-costs/shared';
import { participantAuth, requireParticipant } from '../auth.ts';
import { hashToken, newJoinCode, newParticipantId, newToken } from '../ids.ts';
import { buildProgram, FIRST_STEP_ID, nextStepId } from '../program.ts';
import type { Store } from '../db/store.ts';
import type { ConfigService } from '../config-service.ts';

export interface V1Deps {
  store: Store;
  configService: ConfigService;
  countBackups: () => number;
}

function uniqueJoinCode(store: Store): string {
  for (let attempt = 0; attempt < 12; attempt += 1) {
    const code = newJoinCode();
    if (!store.joinCodeExists(code)) return code;
  }
  throw new Error('Could not generate a unique join code after 12 attempts');
}

export async function registerV1Routes(app: FastifyInstance, deps: V1Deps): Promise<void> {
  const { store, configService, countBackups } = deps;
  const authenticate = participantAuth(store);

  /* -- Enrollment ---------------------------------------------------------- */

  app.post('/v1/enroll', async (request, reply) => {
    const body = enrollRequestSchema.parse(request.body);
    const now = Date.now();

    const id = newParticipantId();
    const token = newToken();

    // Fail closed when the gift-link pool is dry. Enrolling someone we cannot
    // pay is worse than turning them away: they would complete the study and
    // then find there is no subscription for them.
    if (store.countUnassignedGiftLinks() === 0) {
      request.log.error('Gift-link pool is empty; refusing to enroll.');
      return reply
        .code(503)
        .send({ error: 'no_gift_links', message: 'Enrollment is temporarily unavailable.' });
    }

    const participant = store.createParticipant({
      id,
      tokenHash: hashToken(token),
      joinCode: uniqueJoinCode(store),
      consentVersion: body.consentVersion,
      consentedAt: body.consentedAt,
      extensionVersion: body.extensionVersion,
      currentStepId: FIRST_STEP_ID,
      createdAt: now,
    });

    const giftLink = store.claimGiftLink(participant.id, now);
    if (!giftLink) {
      request.log.error({ participantId: participant.id }, 'Gift-link pool drained mid-enrollment.');
      return reply
        .code(503)
        .send({ error: 'no_gift_links', message: 'Enrollment is temporarily unavailable.' });
    }

    store.upsertStatuses(
      participant.id,
      [
        { key: 'consent_recorded', value: true, ts: body.consentedAt },
        { key: 'enrolled', value: true, ts: now },
      ],
      now,
    );

    // Note what is NOT in this response: the arm. It is never sent to the
    // client, in any form, at any point in the study.
    const response: EnrollResponse = {
      participantId: participant.id,
      token,
      joinCode: participant.joinCode,
      giftLink,
    };
    return reply.code(201).send(response);
  });

  /* -- Hot config ---------------------------------------------------------- */

  app.get('/v1/config', { preHandler: authenticate }, async (request, reply) => {
    const snapshot = configService.current();
    if (request.headers['if-none-match'] === snapshot.etag) {
      return reply.code(304).send();
    }
    return reply.header('etag', snapshot.etag).send(snapshot.config);
  });

  /* -- Step program -------------------------------------------------------- */

  app.get('/v1/next-step', { preHandler: authenticate }, async (request, reply) => {
    const participant = requireParticipant(request);
    const { config } = configService.current();
    return reply.send(
      buildProgram({
        arm: participant.arm,
        currentStepId: participant.currentStepId,
        configuringPhaseMs: config.params.configuringPhaseMs,
        now: Date.now(),
      }),
    );
  });

  app.post('/v1/steps/complete', { preHandler: authenticate }, async (request, reply) => {
    const participant = requireParticipant(request);
    const body = completeStepRequestSchema.parse(request.body);

    store.recordStepCompletion(participant.id, body.stepId, body.ts, body.success);
    // Advance only from the step the participant is actually on, so a late
    // duplicate POST cannot skip them forward.
    if (body.stepId === participant.currentStepId) {
      store.setCurrentStep(participant.id, nextStepId(body.stepId));
    }

    const { config } = configService.current();
    const refreshed = store.getParticipantById(participant.id);
    return reply.send(
      buildProgram({
        arm: participant.arm,
        currentStepId: refreshed?.currentStepId ?? participant.currentStepId,
        configuringPhaseMs: config.params.configuringPhaseMs,
        now: Date.now(),
      }),
    );
  });

  /* -- Telemetry ----------------------------------------------------------- */

  app.post('/v1/telemetry', { preHandler: authenticate }, async (request, reply) => {
    const participant = requireParticipant(request);
    // validateTelemetryBatch = strict schema parse + key-whitelist walk. This
    // is the server half of the no-raw-text invariant: even a compromised or
    // buggy client cannot get free text into the database, because there is no
    // column for it and no schema that admits it.
    const batch = validateTelemetryBatch(request.body);
    const now = Date.now();

    const events = store.insertUsageEvents(participant.id, batch.events, now);
    const statuses = store.upsertStatuses(participant.id, batch.statuses, now);
    const errors = store.insertErrors(participant.id, batch.errors, now);

    return reply.send({ accepted: { events, statuses, errors } });
  });

  app.post('/v1/status', { preHandler: authenticate }, async (request, reply) => {
    const participant = requireParticipant(request);
    const body = statusRequestSchema.parse(request.body);
    const accepted = store.upsertStatuses(participant.id, body.updates, Date.now());
    return reply.send({ accepted });
  });

  app.post('/v1/errors', { preHandler: authenticate }, async (request, reply) => {
    const participant = requireParticipant(request);
    const body = errorsRequestSchema.parse(request.body);
    const accepted = store.insertErrors(participant.id, body.errors, Date.now());
    return reply.send({ accepted });
  });

  /* -- Withdrawal ---------------------------------------------------------- */

  app.post('/v1/withdraw', { preHandler: authenticate }, async (request, reply) => {
    const participant = requireParticipant(request);
    const body = withdrawRequestSchema.parse(request.body);

    // Hard delete of every row, plus a tombstone recording how many backup
    // snapshots still hold this participant. The request is not fully honored
    // until the purge job clears those too — a participant who survives in a
    // snapshot has not been erased.
    const result = store.withdraw(participant.id, body.ts, body.initiatedBy, countBackups());
    request.log.info(
      { participantId: participant.id, pendingBackupPurge: result.pendingBackupPurge },
      'Participant withdrew; live rows purged.',
    );
    return reply.send(result);
  });
}
