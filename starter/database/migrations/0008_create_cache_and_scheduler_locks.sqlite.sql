CREATE TABLE cache_entries (
  cache_key  TEXT PRIMARY KEY CHECK (length(cache_key) > 0 AND length(cache_key) <= 512),
  value_json TEXT NOT NULL CHECK (json_valid(value_json)),
  expires_at TEXT NOT NULL,
  updated_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);

CREATE INDEX idx_cache_entries_expires_at ON cache_entries (expires_at);

CREATE TABLE rate_limit_windows (
  bucket_key TEXT PRIMARY KEY CHECK (length(bucket_key) > 0 AND length(bucket_key) <= 255),
  hits       INTEGER NOT NULL DEFAULT 1 CHECK (hits >= 0),
  reset_at   TEXT NOT NULL
);

CREATE INDEX idx_rate_limit_windows_reset_at ON rate_limit_windows (reset_at);

CREATE TABLE scheduler_leases (
  task_name    TEXT PRIMARY KEY CHECK (length(task_name) > 0 AND length(task_name) <= 128),
  owner_id     TEXT NOT NULL CHECK (length(owner_id) > 0),
  leased_until TEXT,
  last_run_at  TEXT,
  last_status  TEXT NOT NULL CHECK (last_status IN ('running', 'succeeded', 'failed', 'timed_out'))
);

CREATE INDEX idx_scheduler_leases_leased_until ON scheduler_leases (leased_until);
