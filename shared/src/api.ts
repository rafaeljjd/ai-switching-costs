/*
 * Wire schemas for the extension <-> backend REST surface.
 * Both sides import these; neither side may hand-roll a payload shape.
 */

import { z } from 'zod';
import { errorReportSchema, statusUpdateSchema, telemetryBatchSchema } from './telemetry.js';
import { remoteConfigSchema } from './config.js';
import { stepProgramSchema } from './steps.js';

/* POST /v1/enroll ---------------------------------------------------------- */

export const enrollRequestSchema = z
  .object({
    consentVersion: z.string().min(1).max(64),
    consentedAt: z.number().int().nonnegative(),
    extensionVersion: z.string().min(1).max(32),
  })
  .strict();

export type EnrollRequest = z.infer<typeof enrollRequestSchema>;

export const enrollResponseSchema = z
  .object({
    participantId: z.string().min(1).max(64),
    /** Bearer token for all subsequent calls. Distinct from the join code. */
    token: z.string().min(1).max(128),
    /**
     * The opaque code the participant pastes into Qualtrics. Encodes nothing —
     * not the arm, not the participant id, not a timestamp. It is a random key
     * whose only job is joining the extension record to the survey response on
     * the backend.
     */
    joinCode: z.string().min(1).max(32),
    /** This participant's unique claude.ai/gift/redeem link. */
    giftLink: z.string().url().max(512),
  })
  .strict();

export type EnrollResponse = z.infer<typeof enrollResponseSchema>;

/* GET /v1/config ----------------------------------------------------------- */

export const configResponseSchema = remoteConfigSchema;

/* GET /v1/next-step -------------------------------------------------------- */

export const nextStepResponseSchema = stepProgramSchema;

/* POST /v1/steps/:stepId/complete ------------------------------------------ */

export const completeStepRequestSchema = z
  .object({
    stepId: z.string().min(1).max(64),
    ts: z.number().int().nonnegative(),
    success: z.boolean(),
  })
  .strict();

export type CompleteStepRequest = z.infer<typeof completeStepRequestSchema>;

/* POST /v1/telemetry ------------------------------------------------------- */

export const telemetryRequestSchema = telemetryBatchSchema;

export const telemetryResponseSchema = z
  .object({
    accepted: z.object({ events: z.number(), statuses: z.number(), errors: z.number() }).strict(),
  })
  .strict();

/* POST /v1/status ---------------------------------------------------------- */

export const statusRequestSchema = z.object({ updates: z.array(statusUpdateSchema).max(50) }).strict();

/* POST /v1/errors ---------------------------------------------------------- */

export const errorsRequestSchema = z.object({ errors: z.array(errorReportSchema).max(50) }).strict();

/* POST /v1/withdraw -------------------------------------------------------- */

export const withdrawRequestSchema = z
  .object({
    ts: z.number().int().nonnegative(),
    /** 'participant' when initiated in the popup; 'admin' via the admin API. */
    initiatedBy: z.enum(['participant', 'admin']),
  })
  .strict();

export const withdrawResponseSchema = z
  .object({
    purged: z.boolean(),
    /** Backup snapshots still containing this participant, to be purged by the retention job. */
    pendingBackupPurge: z.number().int().nonnegative(),
  })
  .strict();

export type WithdrawResponse = z.infer<typeof withdrawResponseSchema>;

/* Errors ------------------------------------------------------------------- */

export const apiErrorSchema = z
  .object({
    error: z.string().max(64),
    message: z.string().max(256),
  })
  .strict();

export type ApiError = z.infer<typeof apiErrorSchema>;
