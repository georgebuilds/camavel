CREATE TABLE cache_entries (
  cache_key  TEXT PRIMARY KEY CHECK (char_length(cache_key) > 0 AND char_length(cache_key) <= 512),
  value_json JSONB NOT NULL,
  expires_at TIMESTAMPTZ NOT NULL,
  updated_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE INDEX idx_cache_entries_expires_at ON cache_entries (expires_at);

CREATE TABLE rate_limit_windows (
  bucket_key TEXT PRIMARY KEY CHECK (char_length(bucket_key) > 0 AND char_length(bucket_key) <= 255),
  hits       INTEGER NOT NULL DEFAULT 1 CHECK (hits >= 0),
  reset_at   TIMESTAMPTZ NOT NULL
);

CREATE INDEX idx_rate_limit_windows_reset_at ON rate_limit_windows (reset_at);

CREATE TABLE scheduler_leases (
  task_name    TEXT PRIMARY KEY CHECK (char_length(task_name) > 0 AND char_length(task_name) <= 128),
  owner_id     TEXT NOT NULL CHECK (char_length(owner_id) > 0),
  leased_until TIMESTAMPTZ,
  last_run_at  TIMESTAMPTZ,
  last_status  TEXT NOT NULL CHECK (last_status IN ('running', 'succeeded', 'failed', 'timed_out'))
);

CREATE INDEX idx_scheduler_leases_leased_until ON scheduler_leases (leased_until);
