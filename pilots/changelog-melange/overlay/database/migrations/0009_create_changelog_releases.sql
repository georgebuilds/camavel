CREATE TABLE release_channels (
  id UUID PRIMARY KEY,
  slug TEXT NOT NULL UNIQUE CHECK (char_length(slug) BETWEEN 2 AND 48),
  name TEXT NOT NULL CHECK (char_length(name) BETWEEN 2 AND 120),
  created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE TABLE channel_memberships (
  channel_id UUID NOT NULL REFERENCES release_channels(id) ON DELETE CASCADE,
  user_id UUID NOT NULL REFERENCES users(id) ON DELETE CASCADE,
  role TEXT NOT NULL CHECK (role IN ('editor', 'maintainer')),
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  PRIMARY KEY (channel_id, user_id)
);

CREATE TABLE releases (
  id UUID PRIMARY KEY,
  channel_id UUID NOT NULL REFERENCES release_channels(id) ON DELETE CASCADE,
  author_id UUID NOT NULL REFERENCES users(id) ON DELETE RESTRICT,
  semver_tag TEXT NOT NULL CHECK (char_length(semver_tag) BETWEEN 2 AND 48),
  title TEXT NOT NULL CHECK (char_length(title) BETWEEN 3 AND 160),
  breaking_notes TEXT NULL CHECK (breaking_notes IS NULL OR char_length(breaking_notes) <= 8000),
  highlights_md TEXT NOT NULL CHECK (char_length(highlights_md) BETWEEN 1 AND 20000),
  state TEXT NOT NULL DEFAULT 'draft' CHECK (state IN ('draft', 'published')),
  view_count BIGINT NOT NULL DEFAULT 9007199254740995,
  version INTEGER NOT NULL DEFAULT 1 CHECK (version >= 1),
  published_at TIMESTAMPTZ NULL,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  updated_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  CONSTRAINT releases_channel_semver_key UNIQUE (channel_id, semver_tag)
);

CREATE INDEX idx_releases_channel_state_created ON releases (channel_id, state, created_at DESC);
