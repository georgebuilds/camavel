CREATE TABLE posts (
  id           TEXT PRIMARY KEY,
  team_slug    TEXT NOT NULL,
  author_id    TEXT NOT NULL REFERENCES users(id) ON DELETE RESTRICT,
  slug         TEXT NOT NULL,
  title        TEXT NOT NULL,
  body         TEXT NOT NULL,
  status       TEXT NOT NULL DEFAULT 'draft' CHECK (status IN ('draft', 'published')),
  version      INTEGER NOT NULL DEFAULT 1 CHECK (version >= 1),
  published_at TEXT,
  created_at   TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  updated_at   TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  CONSTRAINT posts_team_slug_key UNIQUE (team_slug, slug)
);

CREATE INDEX idx_posts_author_id ON posts (author_id);
CREATE INDEX idx_posts_team_status_created ON posts (team_slug, status, created_at DESC);
