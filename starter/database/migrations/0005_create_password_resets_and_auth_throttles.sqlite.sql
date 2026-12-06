CREATE TABLE password_reset_tokens (
  id          TEXT PRIMARY KEY CHECK (length(id) = 36),
  user_id     TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
  token_hash  TEXT NOT NULL CONSTRAINT password_reset_tokens_token_hash_key UNIQUE
              CHECK (length(token_hash) = 64),
  expires_at  TEXT NOT NULL,
  consumed_at TEXT,
  created_at  TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);

CREATE INDEX idx_password_reset_tokens_user_id ON password_reset_tokens (user_id);
CREATE INDEX idx_password_reset_tokens_expires_at ON password_reset_tokens (expires_at);

CREATE TABLE auth_rate_buckets (
  bucket_key TEXT PRIMARY KEY CHECK (length(bucket_key) > 0 AND length(bucket_key) <= 255),
  attempts   INTEGER NOT NULL DEFAULT 1 CHECK (attempts >= 0),
  reset_at   TEXT NOT NULL
);

CREATE INDEX idx_auth_rate_buckets_reset_at ON auth_rate_buckets (reset_at);
