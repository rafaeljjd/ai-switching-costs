/*
 * ============================================================================
 *  STEP PROGRAM — server-authoritative, arm-agnostic sequencing
 * ============================================================================
 *
 *  The extension never learns its arm. It asks the backend "what does this
 *  participant do next" and executes the returned program. Arm assignment
 *  lives on the server and is joined to the data server-side at analysis time.
 *
 *  Why this shape rather than storing an arm string:
 *  chrome.storage is readable by anyone who opens devtools, so a persisted
 *  `arm: "portability"` would be a client-readable arm value. A program of
 *  steps is not — it describes what to do, not which group you are in, and it
 *  is fetched fresh rather than persisted.
 *
 *  Residual leakage, stated honestly: the client must eventually BEHAVE
 *  differently, so a participant who instruments the running extension during
 *  the configure step can infer their condition. That is irreducible. What
 *  this design does eliminate: arm in the join code, arm at rest in storage,
 *  arm in any telemetry payload, arm inferable from the config (which contains
 *  every plan for everyone), and any user-visible difference. See
 *  docs/BLINDING.md.
 */

import { z } from 'zod';

export const STEP_KINDS = [
  'consent',
  'enroll',
  'show_join_code',
  'redeem_subscription',
  'capture_export',
  /** The blinded "Configuring your setup…" window. Identical in both arms. */
  'configure',
  'verify_deletion',
  'endline_verification',
  'done',
] as const;

export type StepKind = (typeof STEP_KINDS)[number];

export const stepDescriptorSchema = z
  .object({
    id: z.string().min(1).max(64),
    kind: z.enum(STEP_KINDS),
    /**
     * Opaque plan code, present ONLY on the `configure` step. Resolved against
     * `config.plans` at execution time to pick an import mechanism. Both plan
     * codes exist in every participant's config; this field is transient and
     * is never written to storage or telemetry.
     */
    plan: z.string().min(1).max(32).optional(),
    /** Fixed duration of the configure phase. Identical across arms by construction. */
    durationMs: z.number().int().positive().optional(),
  })
  .strict();

export type StepDescriptor = z.infer<typeof stepDescriptorSchema>;

export const stepProgramSchema = z
  .object({
    programId: z.string().min(1).max(64),
    issuedAt: z.number().int().nonnegative(),
    /** The step the participant should be on now. */
    currentStepId: z.string().min(1).max(64),
    steps: z.array(stepDescriptorSchema).min(1).max(32),
  })
  .strict();

export type StepProgram = z.infer<typeof stepProgramSchema>;

export function findStep(program: StepProgram, stepId: string): StepDescriptor | undefined {
  return program.steps.find((step) => step.id === stepId);
}

export function currentStep(program: StepProgram): StepDescriptor | undefined {
  return findStep(program, program.currentStepId);
}
