CREATE TABLE oauth_identities (
  id                TEXT PRIMARY KEY,
  user_id           TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
  provider          TEXT NOT NULL CHECK (length(provider) BETWEEN 1 AND 64),
  provider_user_id  TEXT NOT NULL CHECK (length(provider_user_id) BETWEEN 1 AND 255),
  email             TEXT,
  linked_at         TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  CONSTRAINT uq_oauth_identities_provider_subject
    UNIQUE (provider, provider_user_id)
);

CREATE INDEX idx_oauth_identities_user_id
  ON oauth_identities (user_id);
