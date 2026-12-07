CREATE TABLE workflow_runs (
  id                  TEXT PRIMARY KEY,
  workflow_name       TEXT NOT NULL,
  workflow_version    INTEGER NOT NULL CHECK (workflow_version >= 1),
  idempotency_key     TEXT NOT NULL,
  queue               TEXT NOT NULL DEFAULT 'default',
  status              TEXT NOT NULL CHECK (
                        status IN (
                          'pending', 'running', 'sleeping', 'waiting_event',
                          'compensating', 'completed', 'compensated',
                          'failed', 'cancelled'
                        )
                      ),
  input_json          TEXT NOT NULL CHECK (json_valid(input_json)),
  output_json         TEXT CHECK (output_json IS NULL OR json_valid(output_json)),
  last_error          TEXT,
  correlation_id      TEXT,
  traceparent         TEXT,
  wake_at             TEXT,
  waiting_event_name  TEXT,
  waiting_step_key    TEXT,
  cancel_requested_at TEXT,
  started_at          TEXT,
  completed_at        TEXT,
  created_at          TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  updated_at          TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  CONSTRAINT workflow_runs_name_idem_key UNIQUE (workflow_name, idempotency_key)
);

CREATE INDEX workflow_runs_status_created_idx
  ON workflow_runs (status, created_at DESC, id DESC);

CREATE INDEX workflow_runs_waiting_event_idx
  ON workflow_runs (id, waiting_event_name)
  WHERE status = 'waiting_event';

CREATE TABLE workflow_steps (
  id                    INTEGER PRIMARY KEY AUTOINCREMENT,
  run_id                TEXT NOT NULL REFERENCES workflow_runs (id) ON DELETE CASCADE,
  step_key              TEXT NOT NULL,
  step_kind             TEXT NOT NULL CHECK (step_kind IN ('run', 'sleep', 'wait_event')),
  sequence_no           INTEGER NOT NULL CHECK (sequence_no >= 1),
  status                TEXT NOT NULL CHECK (
                          status IN (
                            'running', 'completed', 'failed', 'waiting',
                            'compensating', 'compensated', 'compensation_failed'
                          )
                        ),
  attempts              INTEGER NOT NULL DEFAULT 0 CHECK (attempts >= 0),
  max_attempts          INTEGER NOT NULL DEFAULT 1 CHECK (max_attempts >= 1),
  has_compensation      INTEGER NOT NULL DEFAULT 0 CHECK (has_compensation IN (0, 1)),
  output_json           TEXT CHECK (output_json IS NULL OR json_valid(output_json)),
  last_error            TEXT,
  compensation_attempts INTEGER NOT NULL DEFAULT 0 CHECK (compensation_attempts >= 0),
  compensation_error    TEXT,
  completed_at          TEXT,
  compensated_at        TEXT,
  created_at            TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  updated_at            TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  CONSTRAINT workflow_steps_run_step_key UNIQUE (run_id, step_key)
);

CREATE INDEX workflow_steps_run_seq_idx
  ON workflow_steps (run_id, sequence_no ASC);

CREATE TABLE workflow_events (
  id                   INTEGER PRIMARY KEY AUTOINCREMENT,
  run_id               TEXT NOT NULL REFERENCES workflow_runs (id) ON DELETE CASCADE,
  event_name           TEXT NOT NULL,
  idempotency_key      TEXT,
  payload_json         TEXT NOT NULL CHECK (json_valid(payload_json)),
  consumed_by_step_key TEXT,
  consumed_at          TEXT,
  created_at           TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);

CREATE INDEX workflow_events_unconsumed_idx
  ON workflow_events (run_id, event_name, id ASC)
  WHERE consumed_by_step_key IS NULL;

CREATE UNIQUE INDEX workflow_events_idem_uniq
  ON workflow_events (run_id, event_name, idempotency_key)
  WHERE idempotency_key IS NOT NULL;
