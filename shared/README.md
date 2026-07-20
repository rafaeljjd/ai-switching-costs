# `@switching-costs/shared` — the contract

The single source of truth that the extension and the backend both import. This
is what makes the repo a monorepo rather than two folders that happen to sit
together: the telemetry shape, config format, taxonomy, and step-program types
are defined **once**, so the two consumers cannot disagree about them, and the
study's central invariants are enforceable at the type level instead of by
discipline.

Nothing in this package touches the network, the filesystem, or `chrome.*`. It
is pure data definitions and pure functions, which is why it is also where most
of the unit tests live.

## What's in here

| File | Owns | Why it matters |
|------|------|----------------|
| `taxonomy.ts` | `TASK_LABELS`, reserved labels, `TAXONOMY_LOCKED` | The locked task categories. Provisional until the team signs off; the prod build refuses to package while unlocked. |
| `classifier-contract.ts` | `formatClassifierInput`, golden examples, `CONTRACT_VERSION` | The exact string fed to the model. The offline trainer must format identically or field accuracy collapses silently and unrecoverably. |
| `telemetry.ts` | `UsageEvent` + strict zod schemas, `makeUsageEvent`, `assertNoFreeText` | Enforces "no raw text leaves the device": there is no text field, and unknown/over-long keys are rejected. |
| `config.ts` | Hot-config + selector schema, `FALLBACK_CONFIG`, plan definitions | Every DOM selector, served by the backend so drift is patchable without a Web Store release. |
| `steps.ts` | Step-program types | The opaque, arm-agnostic instruction list the client executes. |
| `api.ts` | Request/response schemas | Neither side hand-rolls a payload shape. |

## Build & scripts

```bash
npm run build          # tsc → dist/  (backend and extension import from dist)
npm run watch          # rebuild on change
npm run typecheck
npm test               # golden input-format, taxonomy closure, telemetry strictness

npm run emit:contract  # writes dist/classifier-contract.json for the offline trainer
```

## Two things to know before editing

- **Changing `classifier-contract.ts` invalidates an already-trained model.** Bump
  `CONTRACT_VERSION` if you must; the extension records it on every event so a
  mismatch is visible in the data. `GOLDEN_EXAMPLES` is a regression test on both
  sides of the train/serve boundary — see `docs/EVAL.md`.
- **Do not add a text-carrying field to `telemetry.ts`.** Not optional, not
  nullable, not "notes". The absence of one is the study's privacy posture; the
  runtime whitelist and the ESLint boundary rule assume it. See `docs/BLINDING.md`.
