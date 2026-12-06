CREATE TABLE users (
  id                TEXT PRIMARY KEY,
  email             TEXT NOT NULL CONSTRAINT users_email_key UNIQUE,
  password_hash     TEXT NOT NULL,
  email_verified_at TEXT,
  created_at        TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);

CREATE TABLE sessions (
  id             TEXT PRIMARY KEY,
  user_id        TEXT REFERENCES users(id) ON DELETE CASCADE,
  csrf_secret    TEXT NOT NULL,
  payload        TEXT NOT NULL DEFAULT '{}' CHECK (json_valid(payload)),
  last_active_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  expires_at     TEXT NOT NULL
);

CREATE INDEX idx_sessions_user_id ON sessions (user_id);
CREATE INDEX idx_sessions_expires_at ON sessions (expires_at);
