# Runbook

End-to-end operation of the Phase 2 study instrumentation: build, load, walk a
participant, and operate during the run.

## Prerequisites

- Node ≥ 24 (the backend uses the built-in `node:sqlite`, and the toolchain uses
  native TypeScript execution).
- Google Chrome (current stable). Chrome only — do not test other browsers.

## 1. Install and build

```bash
npm install
npm run build:shared          # both extension and backend import shared from dist
```

## 2. Start the backend

```bash
cd backend
cp .env.example .env          # set ADMIN_TOKEN
npm run seed                  # writes config/remote-config.json + 25 PLACEHOLDER gift links
npm run dev                   # http://localhost:8787
```

Load the real gift links before any real participant:

```bash
curl -H "x-admin-token: $ADMIN_TOKEN" -H 'content-type: application/json' \
  -d '{"urls":["https://claude.ai/gift/redeem?code=REAL-1", "..."]}' \
  http://localhost:8787/admin/gift-links
```

## 3. Build and load the extension

```bash
cd extension
npm run dev                   # watches; writes dist/
```

In Chrome: `chrome://extensions` → enable Developer mode → **Load unpacked** →
select `extension/dist`. On install, an onboarding tab opens at the consent gate.

After the first load, copy the extension id from `chrome://extensions` and set
`ALLOWED_ORIGINS=chrome-extension://<id>` in `backend/.env`, then restart the
backend. (In dev, an empty `ALLOWED_ORIGINS` reflects any origin, so this is
optional locally but required before the pilot.)

## 4. Walk a participant

The onboarding tab drives the whole flow. Order (server-authoritative, identical
across arms):

1. **Consent gate** — nothing proceeds until consent is recorded. On agree, the
   extension enrolls: the backend assigns an arm (invisibly), issues an opaque
   join code, and hands out a gift link.
2. **Join code** — participant copies it and pastes it into Qualtrics.
3. **Redeem** — participant opens the gift link and redeems in the browser. The
   claude.ai content script detects the paid session and records
   `redemption_complete` with a timestamp. The Continue button enables itself.
4. **Capture export** — participant runs the export prompt in ChatGPT (manually)
   and pastes the result. The extension computes counts, discards the text, and
   starts the configure phase.
5. **Configuring your setup…** — a fixed-duration progress screen, identical for
   every participant. Underneath, the portability arm silently imports memory
   into Claude; the control arm does nothing. Both open and close a claude.ai
   tab on the same schedule. The screen ends at exactly the configured duration.
6. **Clear ChatGPT memory** — participant deletes memory/history in ChatGPT
   (manually); the extension records observed before/after counts.
7. **Endline** — participant asks Claude "what do you remember about me?" and
   confirms.
8. **Done** — the extension keeps logging quietly.

Prompts typed into ChatGPT or Claude throughout are classified on-device and
logged as labels.

## 5. Operate during the run

- **Selector drift** (highest-frequency task): `GET /admin/selector-misses`. If a
  key spikes, patch `backend/config/remote-config.json` and bump `version`. See
  `docs/SELECTORS.md`. No redeploy.
- **A participant's run broke**: `GET /admin/participants/:id/summary` shows their
  status flags, recent errors (with the failing step + selector), and event
  counts per platform.
- **Gift-link pool**: `GET /admin/gift-links/status`. Enrollment fails closed at
  zero — top up before it empties.
- **Config health**: `GET /healthz` → `configDegraded: true` means every
  participant is on bundled fallback selectors. Alert on it.
- **The assignment table** (for the Qualtrics merge):
  `GET /admin/assignments?format=csv`.

## 6. Withdrawal / erasure

- Participant: the popup's "Withdraw" button purges their server rows, wipes
  local storage, and makes the content scripts inert.
- By email: `POST /admin/participants/:id/withdraw`.
- **Both leave the participant in backups.** Finish the erasure:
  `cd backend && npm run purge-backups`. Run it on a daily cron.
  `GET /admin/pending-backup-purges` must be empty.

## 7. Switching on the real classifier (main wave)

The pilot ships the placeholder classifier (see `docs/EVAL.md`). To drop in the
fine-tuned model:

1. Place the quantized ONNX model in `extension/assets/models/task-classifier/`
   and the onnxruntime-web wasm binaries in `extension/assets/ort/`.
2. Set `params.classifierImpl = "onnx"` in the served config.
3. Validate in eval mode that the quantized artefact reproduces the offline
   confusion matrix.
4. Lock the taxonomy: fill `TASK_LABELS`, bump `TAXONOMY_VERSION`, set
   `TAXONOMY_LOCKED = true` in `shared/src/taxonomy.ts`. The production build
   refuses to package otherwise.
5. `cd extension && BACKEND_ORIGIN=https://<your-host> npm run build:prod`.

## Tests

```bash
npm test          # all workspaces: shared contract, backend API, extension pipeline
npm run typecheck
```
