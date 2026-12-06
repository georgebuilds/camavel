CREATE TABLE password_reset_tokens (
  id          UUID PRIMARY KEY,
  user_id     UUID NOT NULL REFERENCES users(id) ON DELETE CASCADE,
  token_hash  TEXT NOT NULL CONSTRAINT password_reset_tokens_token_hash_key UNIQUE
              CHECK (char_length(token_hash) = 64),
  expires_at  TIMESTAMPTZ NOT NULL,
  consumed_at TIMESTAMPTZ,
  created_at  TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE INDEX idx_password_reset_tokens_user_id ON password_reset_tokens (user_id);
CREATE INDEX idx_password_reset_tokens_expires_at ON password_reset_tokens (expires_at);

CREATE TABLE auth_rate_buckets (
  bucket_key TEXT PRIMARY KEY CHECK (char_length(bucket_key) > 0 AND char_length(bucket_key) <= 255),
  attempts   INTEGER NOT NULL DEFAULT 1 CHECK (attempts >= 0),
  reset_at   TIMESTAMPTZ NOT NULL
);

CREATE INDEX idx_auth_rate_buckets_reset_at ON auth_rate_buckets (reset_at);
