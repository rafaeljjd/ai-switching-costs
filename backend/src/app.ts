import Fastify, { type FastifyInstance } from 'fastify';
import cors from '@fastify/cors';
import rateLimit from '@fastify/rate-limit';
import { ZodError } from 'zod';
import { RawTextLeakError } from '@switching-costs/shared';
import { registerV1Routes } from './routes/v1.ts';
import { registerAdminRoutes } from './routes/admin.ts';
import type { Store } from './db/store.ts';
import type { ConfigService } from './config-service.ts';

export interface AppOptions {
  store: Store;
  configService: ConfigService;
  adminToken: string;
  allowedOrigins: readonly string[];
  countBackups: () => number;
  logLevel?: string;
}

export async function buildApp(options: AppOptions): Promise<FastifyInstance> {
  const app = Fastify({
    logger: { level: options.logLevel ?? 'info' },
    // The extension sends only small JSON batches. A tight cap is a cheap
    // guard against a bug (or an attacker) posting something large.
    bodyLimit: 1_000_000,
    trustProxy: true,
  });

  await app.register(cors, {
    origin: options.allowedOrigins.length > 0 ? [...options.allowedOrigins] : true,
    methods: ['GET', 'POST'],
    allowedHeaders: ['content-type', 'authorization', 'if-none-match', 'x-admin-token'],
  });

  await app.register(rateLimit, {
    max: 240,
    timeWindow: '1 minute',
  });

  app.setErrorHandler(async (error, request, reply) => {
    if (error instanceof RawTextLeakError) {
      // A client tried to send something outside the telemetry whitelist. Log
      // the PATH only, never the payload — the whole point is that we do not
      // record the offending content.
      request.log.error({ path: error.path }, 'Rejected telemetry: not on the whitelist.');
      return reply.code(400).send({ error: 'schema_rejected', message: 'Payload failed the telemetry whitelist.' });
    }

    if (error instanceof ZodError) {
      // Send back the failing paths, not the values. Values may be participant data.
      const paths = error.issues.map((issue) => issue.path.join('.')).slice(0, 10);
      request.log.warn({ paths }, 'Rejected malformed request body.');
      return reply.code(400).send({ error: 'bad_request', message: `Invalid fields: ${paths.join(', ')}` });
    }

    const failure = error as { statusCode?: number; message?: string };
    const status = failure.statusCode ?? 500;
    if (status >= 500) request.log.error({ err: error }, 'Unhandled error');
    return reply.code(status).send({
      error: status >= 500 ? 'internal_error' : 'bad_request',
      message: status >= 500 ? 'Internal error.' : (failure.message ?? 'Bad request.').slice(0, 256),
    });
  });

  app.get('/healthz', async (_request, reply) => {
    const snapshot = options.configService.current();
    return reply.send({
      ok: true,
      configVersion: snapshot.config.version,
      // True means the served config file is missing or invalid and every
      // participant is running on bundled selectors. Alert on this.
      configDegraded: snapshot.degraded,
    });
  });

  await registerV1Routes(app, {
    store: options.store,
    configService: options.configService,
    countBackups: options.countBackups,
  });

  await registerAdminRoutes(app, {
    store: options.store,
    adminToken: options.adminToken,
    countBackups: options.countBackups,
  });

  return app;
}
