# Blinding & privacy: how the invariants are enforced

Three constraints override every other design choice. This document says, for
each, exactly where in the code it is enforced — so a reviewer can check it and
a future editor can see what they must not break.

## 1. Blinding — nothing user-visible differs across arms

The extension **never learns its arm**. Arm assignment lives only in the
backend (`backend/src/randomization.ts`, `participants.arm`) and is joined to the
data server-side.

- **§2 vs §9 conflict, resolved toward §9.** The brief's §2 asks to persist the
  arm in local storage; §9 forbids any client-readable arm value. `chrome.storage`
  is readable via devtools, so both cannot hold. Resolution: the client stores no
  arm. It executes an **opaque step program** issued by
  `GET /v1/next-step` (`backend/src/program.ts`). Both arms get the same steps in
  the same order with the same `configure` duration; the only per-arm datum is an
  **opaque plan code** (`pl_7f2ac1` / `pl_9d3b8e`) on the configure step, which
  maps to an import mechanism, not a group name.
- The plan code touches storage only transiently (`_pendingConfigure` in
  `extension/src/background/state.ts`), for the length of one configure run, and
  is cleared afterwards.
- Both plan codes ship in **every** participant's served config
  (`config.plans`), so the config file distinguishes nobody.
- Participant-facing copy (`extension/src/common/copy.ts`) is identical for
  everyone; no string is conditioned on the program or plan.
- **The configure phase** (`extension/src/background/configure.ts`) is the
  load-bearing surface:
  - It ends at exactly the configured duration, **regardless of the work**. A
    hung or slow import is abandoned, not awaited — otherwise the treatment arm's
    phase would run long and the duration would leak the arm. This is tested in
    `configure.test.ts`.
  - Both arms open and close a claude.ai tab on the same schedule. Automating the
    import necessarily opens a visible tab; MV3 offers no hidden context that can
    host cross-origin claude.ai, so the control arm opens an identical tab it
    simply does not inject into.
  - Import errors never surface — no toast, no retry, no UI change. They go to
    error telemetry only.
  - `import_success` is recorded (for the treatment arm) but never shown.

**Residual leakage, stated honestly.** The client must eventually *behave*
differently, so a participant who instruments the running extension during the
configure step can infer their condition. That is irreducible for any client
that does real work. What this design eliminates: arm in the join code, arm at
rest in storage, arm in any telemetry payload, arm inferable from the served
config, and any *user-visible* difference in UI, timing, or tab behaviour.

## 2. No raw content persistence

Prompt text and export text exist only transiently, in memory, and are turned
into labels or counts and dropped. Four enforcement layers:

1. **Type level.** `UsageEvent` (`shared/src/telemetry.ts`) has no text field and
   is constructible only via `makeUsageEvent`, which takes a length, never a
   string. The storage queue (`state.ts`) is typed as these types, so nothing
   text-shaped fits.
2. **Runtime, client.** `assertNoFreeText` walks every outbound batch and rejects
   any non-whitelisted key or any over-long string, immediately before `fetch`
   (`api-client.ts` → `sendTelemetry`).
3. **Runtime, server.** `POST /v1/telemetry` runs the same `.strict()` schema +
   whitelist walk (`validateTelemetryBatch`). No database column can hold text;
   the one payload-bearing field (`export_metadata`) is counts-only and
   re-validated at the write boundary.
4. **Lint.** `eslint.config.js` forbids the classifier / text-handling modules
   from importing storage or network code at all.

Text paths and where they die:
- **Prompt:** content script reads the composer at submit →
  `PROMPT_SUBMITTED` message → service worker → offscreen doc → Web Worker →
  `{label, confidence}`. `extension/src/background/logging.ts` builds the event
  from the label and a length; the text reference is dropped on return.
- **Export:** pasted in the onboarding UI → `computeExportMetadata`
  (`common/export-metadata.ts`) returns counts → handed to the import mechanism
  (where the program calls for one) → reference released. Never written to
  storage.

Verify live: run the flow with devtools open and confirm no `chrome.storage`
value and no request body contains a known sentinel prompt. The backend test
`api.test.ts` ("rejects a batch carrying prompt text") pins the server half.

## 3. No automated interaction with ChatGPT

The extension observes the participant's own ChatGPT activity; it never acts on
ChatGPT's behalf. Automation is allowed on Claude only.

- `extension/src/content/chatgpt.ts` and the shared observer
  (`content/observer.ts`) are strictly read-only: capture-phase listeners that
  read the composer at submit and a MutationObserver that counts messages.
  Nothing dispatches a click, sets a value, or submits.
- The only automation in the codebase is the memory import, and it runs **only**
  in the claude.ai tab, injected by `background/import-mechanism.ts`.
- ChatGPT memory/history deletion is participant-performed; the extension records
  observed before/after counts (`PAGE_STATE` → `handleDeletionObservation`), it
  does not delete.

If you are about to add a `.click()` or a value setter that runs on
chatgpt.com, stop — that is the one thing this half of the study must not do.
