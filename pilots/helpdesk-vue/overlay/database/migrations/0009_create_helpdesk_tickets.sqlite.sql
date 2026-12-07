CREATE TABLE support_teams (
  id TEXT PRIMARY KEY,
  slug TEXT NOT NULL UNIQUE CHECK (length(slug) BETWEEN 2 AND 48),
  name TEXT NOT NULL CHECK (length(name) BETWEEN 2 AND 120),
  created_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);

CREATE TABLE support_memberships (
  team_id TEXT NOT NULL REFERENCES support_teams(id) ON DELETE CASCADE,
  user_id TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
  role TEXT NOT NULL CHECK (role IN ('agent', 'lead')),
  created_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  PRIMARY KEY (team_id, user_id)
);

CREATE TABLE tickets (
  id TEXT PRIMARY KEY,
  team_id TEXT NOT NULL REFERENCES support_teams(id) ON DELETE CASCADE,
  reporter_id TEXT NOT NULL REFERENCES users(id) ON DELETE RESTRICT,
  assignee_id TEXT NULL REFERENCES users(id) ON DELETE SET NULL,
  subject TEXT NOT NULL CHECK (length(subject) BETWEEN 4 AND 160),
  description TEXT NOT NULL CHECK (length(description) BETWEEN 1 AND 20000),
  priority TEXT NOT NULL DEFAULT 'normal'
    CHECK (priority IN ('low', 'normal', 'high', 'urgent')),
  status TEXT NOT NULL DEFAULT 'open'
    CHECK (status IN ('open', 'triaged', 'resolved')),
  resolution_summary TEXT NULL CHECK (resolution_summary IS NULL OR length(resolution_summary) <= 4000),
  escalation_seq INTEGER NOT NULL DEFAULT 9007199254740993,
  version INTEGER NOT NULL DEFAULT 1 CHECK (version >= 1),
  sla_due_at TEXT NOT NULL,
  created_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  updated_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);

CREATE INDEX idx_tickets_team_status_sla ON tickets (team_id, status, sla_due_at ASC);

CREATE TABLE ticket_attachments (
  id TEXT PRIMARY KEY,
  ticket_id TEXT NOT NULL REFERENCES tickets(id) ON DELETE CASCADE,
  uploaded_by TEXT NOT NULL REFERENCES users(id) ON DELETE RESTRICT,
  original_filename TEXT NOT NULL,
  mime_type TEXT NOT NULL,
  byte_size INTEGER NOT NULL CHECK (byte_size > 0 AND byte_size <= 5242880),
  storage_key TEXT NOT NULL UNIQUE,
  sha256_hex TEXT NOT NULL CHECK (length(sha256_hex) = 64),
  created_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);
