CREATE TABLE personal_access_tokens (
  id                    TEXT PRIMARY KEY,
  user_id               TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
  name                  TEXT NOT NULL
                          CONSTRAINT personal_access_tokens_name_len_chk
                          CHECK (length(name) BETWEEN 1 AND 80),
  lookup_id             TEXT NOT NULL
                          CONSTRAINT personal_access_tokens_lookup_id_key UNIQUE
                          CONSTRAINT personal_access_tokens_lookup_id_chk
                          CHECK (length(lookup_id) = 12
                                 AND lookup_id NOT GLOB '*[^0-9A-Za-z]*'),
  token_hash            TEXT NOT NULL
                          CONSTRAINT personal_access_tokens_token_hash_key UNIQUE
                          CONSTRAINT personal_access_tokens_token_hash_chk
                          CHECK (length(token_hash) = 64
                                 AND token_hash NOT GLOB '*[^0-9a-f]*'),
  abilities             TEXT NOT NULL
                          CONSTRAINT personal_access_tokens_abilities_chk
                          CHECK (json_valid(abilities)
                                 AND json_array_length(abilities) > 0),
  origin                TEXT NOT NULL
                          CONSTRAINT personal_access_tokens_origin_chk
                          CHECK (origin IN ('settings', 'cli', 'password', 'device')),
  origin_ref            TEXT,
  created_at            TEXT NOT NULL,
  expires_at            TEXT NOT NULL
                          CONSTRAINT personal_access_tokens_expiry_chk
                          CHECK (expires_at > created_at),
  last_used_at          TEXT,
  revoked_at            TEXT,
  revoked_reason        TEXT
                          CONSTRAINT personal_access_tokens_revoked_reason_chk
                          CHECK (revoked_reason IS NULL
                                 OR revoked_reason IN ('owner', 'operator',
                                    'password_reset', 'origin_revoked', 'rotated',
                                    'signed_out_everywhere')),
  last_used_ip          TEXT,
  last_used_user_agent  TEXT,
  CONSTRAINT personal_access_tokens_revocation_pair_chk
    CHECK ((revoked_at IS NULL) = (revoked_reason IS NULL))
);

CREATE INDEX idx_personal_access_tokens_user_created
  ON personal_access_tokens (user_id, created_at DESC);

CREATE INDEX idx_personal_access_tokens_user_active_expiry
  ON personal_access_tokens (user_id, expires_at)
  WHERE revoked_at IS NULL;

CREATE INDEX idx_personal_access_tokens_user_origin_ref
  ON personal_access_tokens (user_id, origin_ref)
  WHERE origin_ref IS NOT NULL;

CREATE INDEX idx_personal_access_tokens_expires_at
  ON personal_access_tokens (expires_at);

CREATE INDEX idx_personal_access_tokens_revoked_at
  ON personal_access_tokens (revoked_at)
  WHERE revoked_at IS NOT NULL;

CREATE TABLE personal_access_token_events (
  id           INTEGER PRIMARY KEY AUTOINCREMENT,
  token_id     TEXT,
  user_id      TEXT REFERENCES users(id) ON DELETE SET NULL,
  lookup_id    TEXT,
  event        TEXT NOT NULL
                 CONSTRAINT personal_access_token_events_event_chk
                 CHECK (event IN ('created', 'first_used', 'revoked', 'rotated',
                    'refused_ability', 'refused_revoked', 'refused_expired',
                    'refused_wrong_secret')),
  actor        TEXT NOT NULL,
  detail       TEXT NOT NULL DEFAULT '{}'
                 CONSTRAINT personal_access_token_events_detail_chk
                 CHECK (json_valid(detail) AND json_type(detail) = 'object'),
  ip           TEXT,
  occurred_at  TEXT NOT NULL
);

CREATE INDEX idx_personal_access_token_events_token_time
  ON personal_access_token_events (token_id, occurred_at DESC);

CREATE INDEX idx_personal_access_token_events_user_time
  ON personal_access_token_events (user_id, occurred_at DESC);

CREATE INDEX idx_personal_access_token_events_time
  ON personal_access_token_events (occurred_at);
