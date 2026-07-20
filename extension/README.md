# Research extension (MV3, Chrome)

Passively logs the participant's AI usage on ChatGPT and Claude as **task-type
labels** — never prompt text — and drives the study's onboarding, redemption,
memory export/import, and compliance flows.

Read `docs/BLINDING.md` before changing anything here. The three constraints
(blinding, no raw-text persistence, no ChatGPT automation) are enforced in code,
and the enforcement points are load-bearing.

## Build

```bash
npm install                 # from repo root
npm run build:shared        # extension imports @switching-costs/shared from dist

cd extension
npm run dev                 # watch → dist/ ; BACKEND_ORIGIN defaults to localhost:8787
npm run build               # one-shot dev build
BACKEND_ORIGIN=https://your-host npm run build:prod   # minified; refuses if taxonomy unlocked
```

Load unpacked from `extension/dist` in `chrome://extensions` (Developer mode).

## Architecture

| Piece | File(s) | Role |
|-------|---------|------|
| Service worker | `src/background/index.ts` | Coordinator: state, backend, sync, step flow |
| Persisted state | `src/background/state.ts` | `chrome.storage`; no text field, no arm |
| Classifier host | `src/background/classifier-host.ts` | Talks to the offscreen doc |
| Offscreen + worker | `src/offscreen/*` | Hosts the classifier Web Worker (text dies here) |
| Classifier seam | `src/classifier/*` | `classify(text, labelWindow)`; placeholder + ONNX |
| Logging pipeline | `src/background/logging.ts` | Prompt → label + length; rolling label window |
| Configure phase | `src/background/configure.ts` | The blinded "Configuring…" window |
| Import mechanism | `src/background/import-mechanism.ts` | Claude-only automation, swappable |
| Sync | `src/background/sync.ts` | Batched, queued-offline telemetry with backoff |
| Content scripts | `src/content/*` | claude.ts (observe + automate-elsewhere), chatgpt.ts (observe only) |
| UI | `src/onboarding/*`, `src/popup/*` | Blinded onboarding + status/withdraw |
| Eval mode | `src/eval/*` | Research-only classifier validation (`docs/EVAL.md`) |

## Why an offscreen document

MV3 gives a service worker no reliable place to run a Web Worker: a content
script can't create the worker (cross-origin), and the service worker can be
evicted mid-inference. The offscreen document is the one context that can own a
long-lived worker — so that is where the classifier runs, and where prompt text
is turned into a label and dropped.

## Classifier

`classify(promptText, labelWindow) -> { label, confidence }`, two
implementations behind one interface, chosen by `params.classifierImpl`:

- **placeholder** (pilot): deterministic hash → label. Accuracy is irrelevant;
  the pilot collects training text. It exercises the whole pipeline including the
  canonical input format, so the fine-tuned model drops in with nothing else new.
- **onnx** (main wave): fine-tuned quantized encoder via transformers.js, loaded
  from bundled assets, WebGPU→WASM, `allowRemoteModels = false`. Built as a
  separate dynamically-imported bundle so the pilot never loads transformers.js.

Confidence below `params.confidenceFloor` records the reserved `uncertain`
label. The model can never emit off-taxonomy.

## Tests

```bash
npm test        # export-metadata parsing, logging window, configure timer, eval metrics
npm run typecheck
```

The configure-timer test is the blinding regression guard: it asserts the phase
ends at the fixed duration even when the import hangs, and that both arms open
and close a tab identically.
