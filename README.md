# AI switching costs

Repo to synchronize on the switching cost project.

## Phase 2 field-experiment instrumentation

A Chrome MV3 research extension plus its study backend, for a field experiment on
AI platform switching costs (existing ChatGPT Plus subscribers, recruited via
Prolific). The extension provisions a Claude subscription, moves ChatGPT memory
into Claude for a randomized subset, and passively logs cross-platform usage
classified into a fixed task taxonomy — **without ever storing prompt text**.

### Layout

```
shared/      contract both sides import: taxonomy, classifier input-format,
             telemetry schemas (strict, no text field), hot-config, step program
backend/     Fastify + SQLite (node:sqlite, WAL), Dockerized. Owns randomization,
             code issuance, telemetry sink, hot-config. See backend/README.md
extension/   MV3 extension (Chrome only). See extension/README.md
docs/        RUNBOOK · SELECTORS · EVAL · BLINDING (+ sample eval fixture)
source/      the existing pilot-1 R analysis (unrelated to this extension)
```

`shared/` is what makes this a monorepo rather than two folders: the telemetry
schema, config format, and taxonomy are one contract that the extension and
backend both import, so "no raw text on the wire" is enforceable at the type
level rather than by discipline.

### Quick start

```bash
npm install
npm run build:shared
npm test                      # 56 tests across the three workspaces

# backend
cd backend && cp .env.example .env && npm run seed && npm run dev

# extension (separate shell)
cd extension && npm run dev   # then Load unpacked from extension/dist in Chrome
```

Full walkthrough: **`docs/RUNBOOK.md`**.

### The three non-negotiable constraints

1. **Blinding** — nothing user-visible differs across arms.
2. **No raw content persistence** — prompt/export text is processed ephemerally
   and never stored, logged, or transmitted.
3. **No automated interaction with ChatGPT** — observe-only on ChatGPT;
   automation allowed on Claude.

Exactly where each is enforced in the code: **`docs/BLINDING.md`**.

### Owed by the research team (placeholders shipped, clearly marked)

1. The locked task taxonomy (`shared/src/taxonomy.ts`; the production build
   refuses to package while `TAXONOMY_LOCKED = false`).
2. The structured memory-export prompt (`extension/src/common/copy.ts`).
3. IRB consent copy (`extension/src/common/copy.ts`).
4. Whether Anthropic supplies a sanctioned memory-import endpoint — changes the
   import mechanism, not its interface (`extension/src/background/import-mechanism.ts`).

The task classifier itself is trained offline after the pilot and drops into the
ONNX slot with no code change; the pilot runs a placeholder. See `docs/EVAL.md`.
