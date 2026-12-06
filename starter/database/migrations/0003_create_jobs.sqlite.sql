CREATE TABLE jobs (
  id              INTEGER PRIMARY KEY AUTOINCREMENT,
  queue           TEXT NOT NULL DEFAULT 'default',
  job_name        TEXT NOT NULL,
  payload_version INTEGER NOT NULL DEFAULT 1 CHECK (payload_version >= 1),
  payload         TEXT NOT NULL CHECK (json_valid(payload)),
  attempts        INTEGER NOT NULL DEFAULT 0 CHECK (attempts >= 0),
  max_attempts    INTEGER NOT NULL DEFAULT 5 CHECK (max_attempts >= 1),
  available_at    TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  leased_until    TEXT,
  leased_by       TEXT,
  created_at      TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);

CREATE INDEX jobs_queue_avail_lease_idx
  ON jobs (queue, available_at, leased_until);

CREATE INDEX jobs_claim_ready_idx
  ON jobs (queue, available_at, id)
  WHERE leased_until IS NULL;

CREATE TABLE failed_jobs (
  id              INTEGER PRIMARY KEY AUTOINCREMENT,
  original_job_id INTEGER NOT NULL CONSTRAINT failed_jobs_original_job_id_key UNIQUE,
  queue           TEXT NOT NULL,
  job_name        TEXT NOT NULL,
  payload_version INTEGER NOT NULL CHECK (payload_version >= 1),
  payload         TEXT NOT NULL CHECK (json_valid(payload)),
  last_error      TEXT NOT NULL,
  failed_at       TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);

CREATE INDEX failed_jobs_failed_at_idx
  ON failed_jobs (failed_at DESC);
