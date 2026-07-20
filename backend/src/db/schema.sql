-- ---------------------------------------------------------------------------
-- Study database schema.
--
-- Note what is absent by construction: there is no column anywhere in this
-- file that can hold prompt text or memory-export text. The only payload-ish
-- column is status_flags.export_metadata, which holds counts and category
-- names, and it is validated against a counts-only schema before it is written.
-- ---------------------------------------------------------------------------

PRAGMA journal_mode = WAL;
PRAGMA foreign_keys = ON;

-- Participants ---------------------------------------------------------------
-- `arm` lives here and ONLY here. It is never returned to the client, never
-- placed in a step program, never derivable from the join code.
CREATE TABLE IF NOT EXISTS participants (
  id                TEXT PRIMARY KEY,
  token_hash        TEXT NOT NULL UNIQUE,
  join_code         TEXT NOT NULL UNIQUE,
  arm               TEXT NOT NULL CHECK (arm IN ('control', 'portability')),
  block_index       INTEGER NOT NULL,
  gift_link_id      INTEGER REFERENCES gift_links (id),
  consent_version   TEXT NOT NULL,
  consented_at      INTEGER NOT NULL,
  extension_version TEXT NOT NULL,
  current_step_id   TEXT NOT NULL,
  created_at        INTEGER NOT NULL,
  withdrawn_at      INTEGER
);

CREATE INDEX IF NOT EXISTS idx_participants_join_code ON participants (join_code);

-- Gift links -----------------------------------------------------------------
-- Bulk-loaded by the research team; one unique claude.ai/gift/redeem URL per
-- participant, handed out at enrollment.
CREATE TABLE IF NOT EXISTS gift_links (
  id                     INTEGER PRIMARY KEY AUTOINCREMENT,
  url                    TEXT NOT NULL UNIQUE,
  assigned_participant_id TEXT REFERENCES participants (id),
  assigned_at            INTEGER,
  created_at             INTEGER NOT NULL
);

CREATE INDEX IF NOT EXISTS idx_gift_links_unassigned
  ON gift_links (assigned_participant_id) WHERE assigned_participant_id IS NULL;

-- Randomization queue --------------------------------------------------------
-- Pre-generated permuted blocks. Enrollment consumes the lowest unconsumed
-- position. Keeping the queue as rows (rather than computing an arm on the fly)
-- makes the assignment sequence auditable after the fact.
CREATE TABLE IF NOT EXISTS assignment_queue (
  position       INTEGER PRIMARY KEY AUTOINCREMENT,
  block_index    INTEGER NOT NULL,
  arm            TEXT NOT NULL CHECK (arm IN ('control', 'portability')),
  participant_id TEXT REFERENCES participants (id),
  consumed_at    INTEGER
);

CREATE INDEX IF NOT EXISTS idx_assignment_queue_unconsumed
  ON assignment_queue (consumed_at) WHERE consumed_at IS NULL;

-- Usage events ---------------------------------------------------------------
-- The scientific payload: one row per participant prompt, on either platform.
-- (participant_id, event_id) is unique so retried batches are idempotent.
CREATE TABLE IF NOT EXISTS usage_events (
  id                   INTEGER PRIMARY KEY AUTOINCREMENT,
  participant_id       TEXT NOT NULL REFERENCES participants (id),
  event_id             TEXT NOT NULL,
  platform             TEXT NOT NULL CHECK (platform IN ('claude', 'chatgpt')),
  ts                   INTEGER NOT NULL,
  label                TEXT NOT NULL,
  confidence           REAL NOT NULL,
  prompt_chars         INTEGER NOT NULL,
  prompt_tokens_approx INTEGER NOT NULL,
  window_size          INTEGER NOT NULL,
  session_id           TEXT NOT NULL,
  classifier_version   TEXT NOT NULL,
  contract_version     TEXT NOT NULL,
  taxonomy_version     TEXT NOT NULL,
  received_at          INTEGER NOT NULL,
  UNIQUE (participant_id, event_id)
);

CREATE INDEX IF NOT EXISTS idx_usage_events_participant_ts ON usage_events (participant_id, ts);
CREATE INDEX IF NOT EXISTS idx_usage_events_platform_ts ON usage_events (platform, ts);

-- Status flags ---------------------------------------------------------------
CREATE TABLE IF NOT EXISTS status_flags (
  participant_id      TEXT NOT NULL REFERENCES participants (id),
  key                 TEXT NOT NULL,
  value               INTEGER NOT NULL,
  ts                  INTEGER NOT NULL,
  -- Counts-only JSON. Validated against exportMetadataSchema before insert.
  export_metadata     TEXT,
  observed_item_count INTEGER,
  received_at         INTEGER NOT NULL,
  PRIMARY KEY (participant_id, key)
);

-- Error telemetry ------------------------------------------------------------
-- Operational data: which step broke, for which participant. No content.
CREATE TABLE IF NOT EXISTS errors (
  id             INTEGER PRIMARY KEY AUTOINCREMENT,
  participant_id TEXT NOT NULL REFERENCES participants (id),
  step           TEXT NOT NULL,
  code           TEXT NOT NULL,
  selector_key   TEXT,
  platform       TEXT,
  ts             INTEGER NOT NULL,
  detail         TEXT,
  received_at    INTEGER NOT NULL
);

CREATE INDEX IF NOT EXISTS idx_errors_participant ON errors (participant_id, ts);
CREATE INDEX IF NOT EXISTS idx_errors_selector ON errors (code, selector_key);

-- Step completions -----------------------------------------------------------
CREATE TABLE IF NOT EXISTS step_completions (
  participant_id TEXT NOT NULL REFERENCES participants (id),
  step_id        TEXT NOT NULL,
  ts             INTEGER NOT NULL,
  success        INTEGER NOT NULL,
  PRIMARY KEY (participant_id, step_id)
);

-- Withdrawals ----------------------------------------------------------------
-- The participant row is deleted; this tombstone records that an erasure
-- happened and tracks whether backups still holding the participant have been
-- purged. An erasure request is not honored until pending_backup_purge is 0.
CREATE TABLE IF NOT EXISTS withdrawals (
  participant_id       TEXT PRIMARY KEY,
  ts                   INTEGER NOT NULL,
  initiated_by         TEXT NOT NULL,
  pending_backup_purge INTEGER NOT NULL,
  purged_backups_at    INTEGER
);

-- Served config versions -----------------------------------------------------
CREATE TABLE IF NOT EXISTS config_versions (
  version    INTEGER PRIMARY KEY,
  payload    TEXT NOT NULL,
  created_at INTEGER NOT NULL
);
