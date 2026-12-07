CREATE TABLE release_channels (
  id TEXT PRIMARY KEY,
  slug TEXT NOT NULL UNIQUE CHECK (length(slug) BETWEEN 2 AND 48),
  name TEXT NOT NULL CHECK (length(name) BETWEEN 2 AND 120),
  created_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);

CREATE TABLE channel_memberships (
  channel_id TEXT NOT NULL REFERENCES release_channels(id) ON DELETE CASCADE,
  user_id TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
  role TEXT NOT NULL CHECK (role IN ('editor', 'maintainer')),
  created_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  PRIMARY KEY (channel_id, user_id)
);

CREATE TABLE releases (
  id TEXT PRIMARY KEY,
  channel_id TEXT NOT NULL REFERENCES release_channels(id) ON DELETE CASCADE,
  author_id TEXT NOT NULL REFERENCES users(id) ON DELETE RESTRICT,
  semver_tag TEXT NOT NULL CHECK (length(semver_tag) BETWEEN 2 AND 48),
  title TEXT NOT NULL CHECK (length(title) BETWEEN 3 AND 160),
  breaking_notes TEXT NULL CHECK (breaking_notes IS NULL OR length(breaking_notes) <= 8000),
  highlights_md TEXT NOT NULL CHECK (length(highlights_md) BETWEEN 1 AND 20000),
  state TEXT NOT NULL DEFAULT 'draft' CHECK (state IN ('draft', 'published')),
  view_count INTEGER NOT NULL DEFAULT 9007199254740995,
  version INTEGER NOT NULL DEFAULT 1 CHECK (version >= 1),
  published_at TEXT NULL,
  created_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  updated_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  CONSTRAINT releases_channel_semver_key UNIQUE (channel_id, semver_tag)
);

CREATE INDEX idx_releases_channel_state_created ON releases (channel_id, state, created_at DESC);
