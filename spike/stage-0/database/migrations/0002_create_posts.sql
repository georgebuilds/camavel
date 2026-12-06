CREATE TABLE posts (
  id           UUID PRIMARY KEY,
  team_slug    TEXT NOT NULL,
  author_id    UUID NOT NULL REFERENCES users(id) ON DELETE RESTRICT,
  slug         TEXT NOT NULL,
  title        TEXT NOT NULL,
  body         TEXT NOT NULL,
  status       TEXT NOT NULL DEFAULT 'draft' CHECK (status IN ('draft', 'published')),
  version      INTEGER NOT NULL DEFAULT 1 CHECK (version >= 1),
  published_at TIMESTAMPTZ,
  created_at   TIMESTAMPTZ NOT NULL DEFAULT now(),
  updated_at   TIMESTAMPTZ NOT NULL DEFAULT now(),
  CONSTRAINT posts_team_slug_key UNIQUE (team_slug, slug)
);

CREATE INDEX idx_posts_author_id ON posts (author_id);
CREATE INDEX idx_posts_team_status_created ON posts (team_slug, status, created_at DESC);
