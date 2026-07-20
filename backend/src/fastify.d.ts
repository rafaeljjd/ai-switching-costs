import type { ParticipantRecord } from './db/store.ts';

declare module 'fastify' {
  interface FastifyRequest {
    /** Set by the participant-auth preHandler. Absent on public and admin routes. */
    participant?: ParticipantRecord;
  }
}
