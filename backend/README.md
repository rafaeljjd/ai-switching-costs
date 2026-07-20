# Study backend

Fastify + SQLite (WAL) on Node's built-in `node:sqlite`. No native modules, no
build toolchain, one process, one file on disk. Dockerized so the Stanford team
can stand it up on whatever US box they prefer.

This service owns three things the rest of the system must never own:

1. **Randomization.** Arm assignment happens here and nowhere else.
2. **The join table.** Join code → participant → arm, for merging with Qualtrics.
3. **The step program.** What each participant does next, without telling them
   which group they are in.

---

## Quick start

```bash
npm install                     # from the repo root
npm run build:shared            # backend imports @switching-costs/shared from dist
cd backend
cp .env.example .env            # set ADMIN_TOKEN
npm run seed                    # writes config/remote-config.json + placeholder gift links
npm run dev                     # http://127.0.0.1:8787
npm test
```

Docker:

```bash
cd backend
ADMIN_TOKEN=$(openssl rand -base64 32) docker compose up --build
```

---

## The assignment table

`participants.arm` is the only place an arm is recorded. It is:

- never returned by any `/v1/*` endpoint,
- never present in a step program,
- never derivable from the join code,
- never sent in telemetry.

The extension cannot read it, and neither can the participant.

**Arm → plan code** (the mapping, documented here and only here — see
`src/program.ts`):

| Arm           | Plan code   | Import mechanism |
| ------------- | ----------- | ---------------- |
| `control`     | `pl_7f2ac1` | `none`           |
| `portability` | `pl_9d3b8e` | `dom`            |

Both plan codes ship in **every** participant's config, so the config file
distinguishes nobody. The participant's own code appears only in the transient
`configure` step and is never persisted client-side.

**Blocked randomization.** Arms are drawn from pre-generated permuted blocks of
`BLOCK_SIZE` (default 4: two of each). Prolific studies stop when the quota
fills, not when the design says so, and blocking keeps the arms balanced when
that happens. The realised sequence is stored as rows in `assignment_queue`, so
the assignment order is auditable after the run rather than being an unverifiable
claim about an RNG.

Export the join table:

```bash
curl -H "x-admin-token: $ADMIN_TOKEN" 'http://localhost:8787/admin/assignments?format=csv'
```

---

## Code issuance

`POST /v1/enroll` is the only way a participant record is created. In one
transaction it draws an arm, generates a join code, and claims a gift link.

**The join code encodes nothing.** Eight characters from a 31-symbol alphabet
(no `I`, `L`, `O`, `0`, `1` — participants read it off a popup and type it into
Qualtrics), drawn from the CSPRNG, uniqueness enforced by a `UNIQUE` index.
There is no arm bit, no checksum, no timestamp, nothing to decode. Its only job
is joining the extension record to the survey response, server-side.

The bearer token is separate from the join code and stored as a SHA-256 hash, so
a database dump does not yield working credentials.

**Enrollment fails closed when the gift-link pool is empty** (503
`no_gift_links`). Enrolling someone we cannot pay is worse than turning them
away: they would complete the study and then discover there is no subscription.
Monitor the pool:

```bash
curl -H "x-admin-token: $ADMIN_TOKEN" http://localhost:8787/admin/gift-links/status
curl -H "x-admin-token: $ADMIN_TOKEN" -H 'content-type: application/json' \
  -d '{"urls":["https://claude.ai/gift/redeem?code=REAL-1"]}' \
  http://localhost:8787/admin/gift-links
```

---

## Config format

`config/remote-config.json`, validated against `remoteConfigSchema` in
`@switching-costs/shared`. This is the single highest-leverage operational
control in the study: every DOM selector the extension uses lives here, so when
ChatGPT or Claude changes their markup you fix it in minutes instead of waiting
days for a Chrome Web Store review.

**Patching selector drift mid-study:**

1. `GET /admin/selector-misses` — a rising count on one key means that platform
   just changed and logging is degrading right now.
2. Edit the chain for that key in `config/remote-config.json`. Chains are
   ordered fallbacks; the extension uses the first that matches, so you can
   prepend a new selector and leave the old one as a backstop.
3. Bump `version`.
4. Save. The file is re-read on mtime change — no restart, no redeploy.

Two safety behaviours worth knowing:

- A **malformed** edit is rejected and the previous good config keeps serving.
  A typo at 2am must not take logging offline for every participant at once.
- A **lower** `version` than the one currently served is ignored, because that
  is almost always an accidental revert or a bad merge.

`GET /healthz` reports `configDegraded: true` when the file is missing or
invalid and everyone is running on bundled fallback selectors. Alert on it.

The full selector inventory is in `docs/SELECTORS.md`.

---

## Endpoints

Participant routes take `Authorization: Bearer <token>`; admin routes take
`x-admin-token`.

| Route                                   | Purpose                                              |
| --------------------------------------- | ---------------------------------------------------- |
| `POST /v1/enroll`                       | Create participant, assign arm, issue code + gift link |
| `GET  /v1/config`                       | Hot config (ETag / 304)                              |
| `GET  /v1/next-step`                    | Step program                                         |
| `POST /v1/steps/complete`               | Mark a step done, advance                            |
| `POST /v1/telemetry`                    | Batched labels + statuses + errors                   |
| `POST /v1/status`                       | Status flags                                         |
| `POST /v1/errors`                       | Error telemetry                                      |
| `POST /v1/withdraw`                     | Participant-initiated erasure                        |
| `GET  /admin/assignments`               | Join code ↔ arm (`?format=csv`)                      |
| `POST /admin/gift-links`                | Bulk-load redemption links                           |
| `GET  /admin/selector-misses`           | Drift dashboard (`?sinceHours=24`)                   |
| `GET  /admin/participants/:id/summary`  | Where a run broke                                    |
| `POST /admin/participants/:id/withdraw` | Erasure requested by email                           |
| `GET  /admin/pending-backup-purges`     | Erasures not yet complete                            |
| `GET  /healthz`                         | Liveness + config status                             |

---

## What cannot reach this database

There is no column anywhere in `schema.sql` that can hold prompt text or
memory-export text. `POST /v1/telemetry` runs `validateTelemetryBatch`, which is
a `.strict()` schema parse plus a key-whitelist walk over the entire object
graph, rejecting any unknown key and any string longer than 128 characters. Even
a compromised or buggy client cannot get free text in.

The one payload-bearing field is `status_flags.export_metadata`, and it is
counts only — item count, word count, which categories were present — re-validated
at the write boundary in `SqliteStore.upsertStatuses` rather than trusted from
the route.

Error telemetry records *that* a step failed and *which selector* broke. Never a
message body, never page text, never a stack trace (stacks can carry URLs with
query parameters).

---

## Data governance (IRB)

**Encryption at rest.** The application does not encrypt the SQLite file; put
`/data` and `/backups` on an encrypted volume (LUKS on Linux, encrypted EBS or
persistent disk on a cloud box). Volume-level encryption is easier to document
in the HRPP protocol and has no driver dependency to maintain across the run.

**Backups.** The compose file snapshots nightly to `/backups` and keeps 30.
Snapshots are plain SQLite files — that is deliberate, and it is what makes the
next section exact.

**Withdrawal.** `POST /v1/withdraw` hard-deletes every row for the participant
(events, statuses, errors, step completions, the participant record), detaches
their randomization slot, and returns the gift link to the pool. It then writes
a tombstone recording how many backups still contain them.

**Deleting live rows is not erasure.** The participant persists in every
snapshot taken while they were enrolled. Finish the job:

```bash
npm run purge-backups -- --dry-run
npm run purge-backups
```

This opens each snapshot and deletes that participant's rows in place, then
`VACUUM`s so the pages are reclaimed rather than merely unlinked — no other
participant's backup history is discarded. Run it on a daily cron and after any
ad-hoc withdrawal. `GET /admin/pending-backup-purges` lists erasure requests
that are not yet complete; that list should be empty.

---

## Swapping SQLite for Postgres

Every route talks to the `Store` interface in `src/db/store.ts`, never to SQLite
directly. Moving to Postgres means writing one more implementation of that
interface — no route changes.

Whether you need to is an open question, not a foregone one: the write pattern
is low-frequency batched telemetry, and SQLite in WAL mode will plausibly carry
the main wave at single-digit-thousands of participants. Load-test before
adding a second service to operate mid-study.
