CREATE TABLE oauth_identities (
  id                UUID PRIMARY KEY,
  user_id           UUID NOT NULL REFERENCES users(id) ON DELETE CASCADE,
  provider          TEXT NOT NULL CHECK (length(provider) BETWEEN 1 AND 64),
  provider_user_id  TEXT NOT NULL CHECK (length(provider_user_id) BETWEEN 1 AND 255),
  email             TEXT,
  linked_at         TIMESTAMPTZ NOT NULL DEFAULT now(),
  CONSTRAINT uq_oauth_identities_provider_subject
    UNIQUE (provider, provider_user_id)
);

CREATE INDEX idx_oauth_identities_user_id
  ON oauth_identities (user_id);
