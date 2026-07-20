import type { FastifyReply, FastifyRequest } from 'fastify';
import { hashToken, safeEqual } from './ids.ts';
import type { ParticipantRecord, Store } from './db/store.ts';

function bearer(request: FastifyRequest): string | null {
  const header = request.headers.authorization;
  if (typeof header !== 'string') return null;
  const [scheme, token] = header.split(' ');
  if (scheme?.toLowerCase() !== 'bearer' || !token) return null;
  return token;
}

/**
 * Participant auth. Tokens are stored hashed, so a database dump does not
 * yield working credentials.
 */
export function participantAuth(store: Store) {
  return async function preHandler(request: FastifyRequest, reply: FastifyReply): Promise<void> {
    const token = bearer(request);
    if (!token) {
      await reply.code(401).send({ error: 'unauthorized', message: 'Missing bearer token.' });
      return;
    }

    const participant = store.getParticipantByTokenHash(hashToken(token));
    if (!participant) {
      await reply.code(401).send({ error: 'unauthorized', message: 'Unknown token.' });
      return;
    }

    if (participant.withdrawnAt !== null) {
      // Withdrawn participants are inert: no reads, no writes, no telemetry.
      await reply.code(410).send({ error: 'withdrawn', message: 'Participant has withdrawn.' });
      return;
    }

    request.participant = participant;
  };
}

export function requireParticipant(request: FastifyRequest): ParticipantRecord {
  const participant = request.participant;
  if (!participant) throw new Error('Route is missing the participantAuth preHandler');
  return participant;
}

export function adminAuth(adminToken: string) {
  return async function preHandler(request: FastifyRequest, reply: FastifyReply): Promise<void> {
    const supplied = request.headers['x-admin-token'];
    if (typeof supplied !== 'string' || !safeEqual(supplied, adminToken)) {
      await reply.code(401).send({ error: 'unauthorized', message: 'Bad admin token.' });
    }
  };
}
