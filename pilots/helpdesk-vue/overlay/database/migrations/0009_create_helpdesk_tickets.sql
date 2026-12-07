CREATE TABLE support_teams (
  id UUID PRIMARY KEY,
  slug TEXT NOT NULL UNIQUE CHECK (char_length(slug) BETWEEN 2 AND 48),
  name TEXT NOT NULL CHECK (char_length(name) BETWEEN 2 AND 120),
  created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE TABLE support_memberships (
  team_id UUID NOT NULL REFERENCES support_teams(id) ON DELETE CASCADE,
  user_id UUID NOT NULL REFERENCES users(id) ON DELETE CASCADE,
  role TEXT NOT NULL CHECK (role IN ('agent', 'lead')),
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  PRIMARY KEY (team_id, user_id)
);

CREATE TABLE tickets (
  id UUID PRIMARY KEY,
  team_id UUID NOT NULL REFERENCES support_teams(id) ON DELETE CASCADE,
  reporter_id UUID NOT NULL REFERENCES users(id) ON DELETE RESTRICT,
  assignee_id UUID NULL REFERENCES users(id) ON DELETE SET NULL,
  subject TEXT NOT NULL CHECK (char_length(subject) BETWEEN 4 AND 160),
  description TEXT NOT NULL CHECK (char_length(description) BETWEEN 1 AND 20000),
  priority TEXT NOT NULL DEFAULT 'normal'
    CHECK (priority IN ('low', 'normal', 'high', 'urgent')),
  status TEXT NOT NULL DEFAULT 'open'
    CHECK (status IN ('open', 'triaged', 'resolved')),
  resolution_summary TEXT NULL CHECK (resolution_summary IS NULL OR char_length(resolution_summary) <= 4000),
  escalation_seq BIGINT NOT NULL DEFAULT 9007199254740993,
  version INTEGER NOT NULL DEFAULT 1 CHECK (version >= 1),
  sla_due_at TIMESTAMPTZ NOT NULL,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  updated_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE INDEX idx_tickets_team_status_sla ON tickets (team_id, status, sla_due_at ASC);

CREATE TABLE ticket_attachments (
  id UUID PRIMARY KEY,
  ticket_id UUID NOT NULL REFERENCES tickets(id) ON DELETE CASCADE,
  uploaded_by UUID NOT NULL REFERENCES users(id) ON DELETE RESTRICT,
  original_filename TEXT NOT NULL,
  mime_type TEXT NOT NULL,
  byte_size BIGINT NOT NULL CHECK (byte_size > 0 AND byte_size <= 5242880),
  storage_key TEXT NOT NULL UNIQUE,
  sha256_hex TEXT NOT NULL CHECK (char_length(sha256_hex) = 64),
  created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);
