/*
 * ============================================================================
 *  STEP PROGRAM CONSTRUCTION — where the arm stops being a name
 * ============================================================================
 *
 *  This module is the only place the arm turns into instructions. Everything
 *  downstream of here — the response body, the extension, the telemetry — sees
 *  a plan code and a duration, never "control" or "portability".
 *
 *  Blinding requirements encoded here:
 *   - Both arms receive the SAME steps in the SAME order. Nothing is skipped.
 *   - Both arms receive the SAME `durationMs` on the configure step.
 *   - The two plan codes are opaque and both exist in every participant's
 *     served config, so the config alone distinguishes nobody.
 */

import type { StepProgram, StepDescriptor } from '@switching-costs/shared';
import type { Arm } from './db/store.ts';

/**
 * Arm -> plan code. THE mapping. Deliberately opaque codes rather than
 * readable names, and documented only here and in backend/README.md — nothing
 * client-side ever needs to know which is which.
 *
 *   pl_7f2ac1 -> importMechanism 'none'  (control)
 *   pl_9d3b8e -> importMechanism 'dom'   (portability)
 */
const PLAN_CODE: Record<Arm, string> = {
  control: 'pl_7f2ac1',
  portability: 'pl_9d3b8e',
};

export const STEP_IDS = {
  showJoinCode: 'show_join_code',
  redeem: 'redeem',
  captureExport: 'capture_export',
  configure: 'configure',
  verifyDeletion: 'verify_deletion',
  endline: 'endline',
  done: 'done',
} as const;

export const FIRST_STEP_ID: string = STEP_IDS.showJoinCode;

/** Fixed order. Advancing means moving one position along this list. */
const STEP_ORDER: readonly string[] = [
  STEP_IDS.showJoinCode,
  STEP_IDS.redeem,
  STEP_IDS.captureExport,
  STEP_IDS.configure,
  STEP_IDS.verifyDeletion,
  STEP_IDS.endline,
  STEP_IDS.done,
];

export function nextStepId(currentStepId: string): string {
  const index = STEP_ORDER.indexOf(currentStepId);
  if (index === -1) return FIRST_STEP_ID;
  return STEP_ORDER[Math.min(index + 1, STEP_ORDER.length - 1)] as string;
}

export function buildProgram(input: {
  arm: Arm;
  currentStepId: string;
  configuringPhaseMs: number;
  now: number;
}): StepProgram {
  const steps: StepDescriptor[] = [
    { id: STEP_IDS.showJoinCode, kind: 'show_join_code' },
    { id: STEP_IDS.redeem, kind: 'redeem_subscription' },
    { id: STEP_IDS.captureExport, kind: 'capture_export' },
    {
      id: STEP_IDS.configure,
      kind: 'configure',
      // Identical duration for every participant. The only per-arm datum in
      // the entire response is this opaque code.
      durationMs: input.configuringPhaseMs,
      plan: PLAN_CODE[input.arm],
    },
    { id: STEP_IDS.verifyDeletion, kind: 'verify_deletion' },
    { id: STEP_IDS.endline, kind: 'endline_verification' },
    { id: STEP_IDS.done, kind: 'done' },
  ];

  return {
    // Constant across arms. A per-arm program id would be an arm label with
    // extra steps.
    programId: 'v1',
    issuedAt: input.now,
    currentStepId: STEP_ORDER.includes(input.currentStepId) ? input.currentStepId : FIRST_STEP_ID,
    steps,
  };
}
