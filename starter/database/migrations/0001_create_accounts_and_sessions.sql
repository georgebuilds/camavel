CREATE TABLE users (
  id                UUID PRIMARY KEY,
  email             TEXT NOT NULL CONSTRAINT users_email_key UNIQUE,
  password_hash     TEXT NOT NULL,
  email_verified_at TIMESTAMPTZ,
  created_at        TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE TABLE sessions (
  id             TEXT PRIMARY KEY,
  user_id        UUID REFERENCES users(id) ON DELETE CASCADE,
  csrf_secret    TEXT NOT NULL,
  payload        JSONB NOT NULL DEFAULT '{}'::jsonb,
  last_active_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  expires_at     TIMESTAMPTZ NOT NULL
);

CREATE INDEX idx_sessions_user_id ON sessions (user_id);
CREATE INDEX idx_sessions_expires_at ON sessions (expires_at);
