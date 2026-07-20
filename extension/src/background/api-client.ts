/*
 * Typed backend client. Every request/response goes through a shared zod
 * schema, and telemetry is run through validateTelemetryBatch (schema +
 * whitelist walk) before it is allowed near the network — the client half of
 * the no-raw-text invariant.
 */

import {
  completeStepRequestSchema,
  configResponseSchema,
  enrollResponseSchema,
  errorsRequestSchema,
  nextStepResponseSchema,
  statusRequestSchema,
  validateTelemetryBatch,
  withdrawResponseSchema,
  type EnrollResponse,
  type RemoteConfig,
  type StepProgram,
  type TelemetryBatch,
  type WithdrawResponse,
} from '@switching-costs/shared';

declare const __BACKEND_ORIGIN__: string;

export const BACKEND_ORIGIN: string = __BACKEND_ORIGIN__;

export class ApiError extends Error {
  constructor(
    public readonly status: number,
    public readonly code: string,
  ) {
    super(`API ${status} ${code}`);
    this.name = 'ApiError';
  }
}

async function request(path: string, init: RequestInit & { token?: string }): Promise<Response> {
  const headers = new Headers(init.headers);
  headers.set('content-type', 'application/json');
  if (init.token) headers.set('authorization', `Bearer ${init.token}`);

  const response = await fetch(`${BACKEND_ORIGIN}${path}`, { ...init, headers });
  if (!response.ok && response.status !== 304) {
    let code = 'http_error';
    try {
      code = ((await response.json()) as { error?: string }).error ?? code;
    } catch {
      /* body was not JSON; keep the generic code */
    }
    throw new ApiError(response.status, code);
  }
  return response;
}

export async function enroll(body: {
  consentVersion: string;
  consentedAt: number;
  extensionVersion: string;
}): Promise<EnrollResponse> {
  const response = await request('/v1/enroll', { method: 'POST', body: JSON.stringify(body) });
  return enrollResponseSchema.parse(await response.json());
}

export async function fetchConfig(token: string, etag: string | null): Promise<RemoteConfig | null> {
  const response = await request('/v1/config', {
    method: 'GET',
    token,
    headers: etag ? { 'if-none-match': etag } : undefined,
  });
  if (response.status === 304) return null;
  return configResponseSchema.parse(await response.json());
}

export async function fetchNextStep(token: string): Promise<StepProgram> {
  const response = await request('/v1/next-step', { method: 'GET', token });
  return nextStepResponseSchema.parse(await response.json());
}

export async function completeStep(
  token: string,
  body: { stepId: string; ts: number; success: boolean },
): Promise<StepProgram> {
  const response = await request('/v1/steps/complete', {
    method: 'POST',
    token,
    body: JSON.stringify(completeStepRequestSchema.parse(body)),
  });
  return nextStepResponseSchema.parse(await response.json());
}

export async function sendTelemetry(token: string, batch: TelemetryBatch): Promise<void> {
  // Last line of client-side defence: strict parse + whitelist walk. If a bug
  // upstream tried to attach text, this throws here, before anything is sent.
  const safe = validateTelemetryBatch(batch);
  await request('/v1/telemetry', { method: 'POST', token, body: JSON.stringify(safe) });
}

export async function sendStatus(
  token: string,
  updates: TelemetryBatch['statuses'],
): Promise<void> {
  await request('/v1/status', {
    method: 'POST',
    token,
    body: JSON.stringify(statusRequestSchema.parse({ updates })),
  });
}

export async function sendErrors(token: string, errors: TelemetryBatch['errors']): Promise<void> {
  await request('/v1/errors', {
    method: 'POST',
    token,
    body: JSON.stringify(errorsRequestSchema.parse({ errors })),
  });
}

export async function withdraw(token: string, ts: number): Promise<WithdrawResponse> {
  const response = await request('/v1/withdraw', {
    method: 'POST',
    token,
    body: JSON.stringify({ ts, initiatedBy: 'participant' }),
  });
  return withdrawResponseSchema.parse(await response.json());
}
