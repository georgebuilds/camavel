(* Dual-dialect PostgreSQL 16 and SQLite 3 WAL persistence for durable step
   workflows, memoized step outputs, buffered events, and saga rollback
   checkpoints. *)

module Migration = struct
  let version = "0010"
  let slug = "create_workflows"

  let sql_postgres =
    {|CREATE TABLE workflow_runs (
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
  input_json          JSONB NOT NULL,
  output_json         JSONB,
  last_error          TEXT,
  correlation_id      TEXT,
  traceparent         TEXT,
  wake_at             TIMESTAMPTZ,
  waiting_event_name  TEXT,
  waiting_step_key    TEXT,
  cancel_requested_at TIMESTAMPTZ,
  started_at          TIMESTAMPTZ,
  completed_at        TIMESTAMPTZ,
  created_at          TIMESTAMPTZ NOT NULL DEFAULT now(),
  updated_at          TIMESTAMPTZ NOT NULL DEFAULT now(),
  CONSTRAINT workflow_runs_name_idem_key UNIQUE (workflow_name, idempotency_key)
);

CREATE INDEX workflow_runs_status_created_idx
  ON workflow_runs (status, created_at DESC, id DESC);

CREATE INDEX workflow_runs_waiting_event_idx
  ON workflow_runs (id, waiting_event_name)
  WHERE status = 'waiting_event';

CREATE TABLE workflow_steps (
  id                    BIGSERIAL PRIMARY KEY,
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
  has_compensation      BOOLEAN NOT NULL DEFAULT false,
  output_json           JSONB,
  last_error            TEXT,
  compensation_attempts INTEGER NOT NULL DEFAULT 0 CHECK (compensation_attempts >= 0),
  compensation_error    TEXT,
  completed_at          TIMESTAMPTZ,
  compensated_at        TIMESTAMPTZ,
  created_at            TIMESTAMPTZ NOT NULL DEFAULT now(),
  updated_at            TIMESTAMPTZ NOT NULL DEFAULT now(),
  CONSTRAINT workflow_steps_run_step_key UNIQUE (run_id, step_key)
);

CREATE INDEX workflow_steps_run_seq_idx
  ON workflow_steps (run_id, sequence_no ASC);

CREATE TABLE workflow_events (
  id                   BIGSERIAL PRIMARY KEY,
  run_id               TEXT NOT NULL REFERENCES workflow_runs (id) ON DELETE CASCADE,
  event_name           TEXT NOT NULL,
  idempotency_key      TEXT,
  payload_json         JSONB NOT NULL,
  consumed_by_step_key TEXT,
  consumed_at          TIMESTAMPTZ,
  created_at           TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE INDEX workflow_events_unconsumed_idx
  ON workflow_events (run_id, event_name, id ASC)
  WHERE consumed_by_step_key IS NULL;

CREATE UNIQUE INDEX workflow_events_idem_uniq
  ON workflow_events (run_id, event_name, idempotency_key)
  WHERE idempotency_key IS NOT NULL;
|}

  let sql_sqlite =
    {|CREATE TABLE workflow_runs (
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
|}

  let sql_of_dialect = function
    | Dialect.Postgres -> sql_postgres
    | Dialect.Sqlite -> sql_sqlite

  let write_to_dir ?(version = version) ~migrations_dir () =
    let ver = String.trim version in
    if String.length ver = 0 then Error "Migration version must not be empty."
    else if not (Sys.file_exists migrations_dir) then
      Error
        (Printf.sprintf "Migrations directory does not exist: %s" migrations_dir)
    else
      let pg_path =
        Filename.concat migrations_dir (Printf.sprintf "%s_%s.sql" ver slug)
      in
      let sqlite_path =
        Filename.concat migrations_dir
          (Printf.sprintf "%s_%s.sqlite.sql" ver slug)
      in
      if Sys.file_exists pg_path then
        Error
          (Printf.sprintf "Refusing to overwrite existing migration file: %s"
             pg_path)
      else if Sys.file_exists sqlite_path then
        Error
          (Printf.sprintf "Refusing to overwrite existing migration file: %s"
             sqlite_path)
      else
        try
          Out_channel.with_open_bin pg_path (fun oc ->
              Out_channel.output_string oc sql_postgres);
          Out_channel.with_open_bin sqlite_path (fun oc ->
              Out_channel.output_string oc sql_sqlite);
          Ok [ pg_path; sqlite_path ]
        with Sys_error msg -> Error msg
end

type run_status =
  | Pending
  | Running
  | Sleeping
  | Waiting_event
  | Compensating
  | Completed
  | Compensated
  | Failed
  | Cancelled

let run_status_to_string = function
  | Pending -> "pending"
  | Running -> "running"
  | Sleeping -> "sleeping"
  | Waiting_event -> "waiting_event"
  | Compensating -> "compensating"
  | Completed -> "completed"
  | Compensated -> "compensated"
  | Failed -> "failed"
  | Cancelled -> "cancelled"

let run_status_of_string s =
  match String.lowercase_ascii (String.trim s) with
  | "pending" -> Ok Pending
  | "running" -> Ok Running
  | "sleeping" -> Ok Sleeping
  | "waiting_event" -> Ok Waiting_event
  | "compensating" -> Ok Compensating
  | "completed" -> Ok Completed
  | "compensated" -> Ok Compensated
  | "failed" -> Ok Failed
  | "cancelled" -> Ok Cancelled
  | other ->
      Error
        (Printf.sprintf
           "Invalid workflow run status %S (expected one of: pending, running, \
            sleeping, waiting_event, compensating, completed, compensated, \
            failed, cancelled)"
           other)

let run_status_of_db s =
  match run_status_of_string s with Ok st -> st | Error msg -> failwith msg

let is_terminal_status = function
  | Completed | Compensated | Failed | Cancelled -> true
  | Pending | Running | Sleeping | Waiting_event | Compensating -> false

type step_kind = Step_run | Step_sleep | Step_wait_event

type step_status =
  | Step_running
  | Step_completed
  | Step_failed
  | Step_waiting
  | Step_compensating
  | Step_compensated
  | Step_compensation_failed

let step_kind_to_string = function
  | Step_run -> "run"
  | Step_sleep -> "sleep"
  | Step_wait_event -> "wait_event"

let step_kind_of_db = function
  | "run" -> Step_run
  | "sleep" -> Step_sleep
  | "wait_event" -> Step_wait_event
  | other -> failwith ("Unknown workflow step_kind: " ^ other)

let step_status_to_string = function
  | Step_running -> "running"
  | Step_completed -> "completed"
  | Step_failed -> "failed"
  | Step_waiting -> "waiting"
  | Step_compensating -> "compensating"
  | Step_compensated -> "compensated"
  | Step_compensation_failed -> "compensation_failed"

let step_status_of_db = function
  | "running" -> Step_running
  | "completed" -> Step_completed
  | "failed" -> Step_failed
  | "waiting" -> Step_waiting
  | "compensating" -> Step_compensating
  | "compensated" -> Step_compensated
  | "compensation_failed" -> Step_compensation_failed
  | other -> failwith ("Unknown workflow step_status: " ^ other)

type run_record = {
  id : string;
  workflow_name : string;
  workflow_version : int;
  idempotency_key : string;
  queue : string;
  status : run_status;
  input_json : string;
  output_json : string option;
  last_error : string option;
  correlation_id : string option;
  traceparent : string option;
  wake_at : Ptime.t option;
  waiting_event_name : string option;
  waiting_step_key : string option;
  cancel_requested_at : Ptime.t option;
  started_at : Ptime.t option;
  completed_at : Ptime.t option;
  created_at : Ptime.t;
  updated_at : Ptime.t;
}

type step_record = {
  id : int64;
  run_id : string;
  step_key : string;
  step_kind : step_kind;
  sequence_no : int;
  status : step_status;
  attempts : int;
  max_attempts : int;
  has_compensation : bool;
  output_json : string option;
  last_error : string option;
  compensation_attempts : int;
  compensation_error : string option;
  completed_at : Ptime.t option;
  compensated_at : Ptime.t option;
  created_at : Ptime.t;
  updated_at : Ptime.t;
}

type event_record = {
  id : int64;
  run_id : string;
  event_name : string;
  idempotency_key : string option;
  payload_json : string;
  consumed_by_step_key : string option;
  consumed_at : Ptime.t option;
  created_at : Ptime.t;
}

type create_run_outcome = Created of run_record | Existing of run_record

let rfc3339_ms t = Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:3 t

let parse_sqlite_ts s =
  match Ptime.of_rfc3339 s with
  | Ok (t, _, _) -> t
  | Error _ -> (
      match Ptime.of_rfc3339 (s ^ "Z") with
      | Ok (t, _, _) -> t
      | Error _ -> Ptime.epoch)

let parse_sqlite_ts_opt = Option.map parse_sqlite_ts

let pg_run_row_type =
  let open Caqti_type in
  t4
    (t5 string string int32 string string)
    (t5 string string (option string) (option string) (option string))
    (t5 (option string) (option ptime) (option string) (option string)
       (option ptime))
    (t4 (option ptime) (option ptime) ptime ptime)

let sqlite_run_row_type =
  let open Caqti_type in
  t4
    (t5 string string int32 string string)
    (t5 string string (option string) (option string) (option string))
    (t5 (option string) (option string) (option string) (option string)
       (option string))
    (t4 (option string) (option string) string string)

let run_of_pg_row
    ( (id, workflow_name, workflow_version, idempotency_key, queue),
      (status, input_json, output_json, last_error, correlation_id),
      ( traceparent,
        wake_at,
        waiting_event_name,
        waiting_step_key,
        cancel_requested_at ),
      (started_at, completed_at, created_at, updated_at) ) =
  {
    id;
    workflow_name;
    workflow_version = Int32.to_int workflow_version;
    idempotency_key;
    queue;
    status = run_status_of_db status;
    input_json;
    output_json;
    last_error;
    correlation_id;
    traceparent;
    wake_at;
    waiting_event_name;
    waiting_step_key;
    cancel_requested_at;
    started_at;
    completed_at;
    created_at;
    updated_at;
  }

let run_of_sqlite_row
    ( (id, workflow_name, workflow_version, idempotency_key, queue),
      (status, input_json, output_json, last_error, correlation_id),
      ( traceparent,
        wake_at,
        waiting_event_name,
        waiting_step_key,
        cancel_requested_at ),
      (started_at, completed_at, created_at, updated_at) ) =
  {
    id;
    workflow_name;
    workflow_version = Int32.to_int workflow_version;
    idempotency_key;
    queue;
    status = run_status_of_db status;
    input_json;
    output_json;
    last_error;
    correlation_id;
    traceparent;
    wake_at = parse_sqlite_ts_opt wake_at;
    waiting_event_name;
    waiting_step_key;
    cancel_requested_at = parse_sqlite_ts_opt cancel_requested_at;
    started_at = parse_sqlite_ts_opt started_at;
    completed_at = parse_sqlite_ts_opt completed_at;
    created_at = parse_sqlite_ts created_at;
    updated_at = parse_sqlite_ts updated_at;
  }

let pg_step_row_type =
  let open Caqti_type in
  t4
    (t5 int64 string string string int32)
    (t5 string int32 int32 bool (option string))
    (t4 (option string) int32 (option string) (option ptime))
    (t3 (option ptime) ptime ptime)

let sqlite_step_row_type =
  let open Caqti_type in
  t4
    (t5 int64 string string string int32)
    (t5 string int32 int32 int (option string))
    (t4 (option string) int32 (option string) (option string))
    (t3 (option string) string string)

let step_of_pg_row
    ( (id, run_id, step_key, step_kind, sequence_no),
      (status, attempts, max_attempts, has_compensation, output_json),
      (last_error, compensation_attempts, compensation_error, completed_at),
      (compensated_at, created_at, updated_at) ) =
  {
    id;
    run_id;
    step_key;
    step_kind = step_kind_of_db step_kind;
    sequence_no = Int32.to_int sequence_no;
    status = step_status_of_db status;
    attempts = Int32.to_int attempts;
    max_attempts = Int32.to_int max_attempts;
    has_compensation;
    output_json;
    last_error;
    compensation_attempts = Int32.to_int compensation_attempts;
    compensation_error;
    completed_at;
    compensated_at;
    created_at;
    updated_at;
  }

let step_of_sqlite_row
    ( (id, run_id, step_key, step_kind, sequence_no),
      (status, attempts, max_attempts, has_compensation, output_json),
      (last_error, compensation_attempts, compensation_error, completed_at),
      (compensated_at, created_at, updated_at) ) =
  {
    id;
    run_id;
    step_key;
    step_kind = step_kind_of_db step_kind;
    sequence_no = Int32.to_int sequence_no;
    status = step_status_of_db status;
    attempts = Int32.to_int attempts;
    max_attempts = Int32.to_int max_attempts;
    has_compensation = has_compensation <> 0;
    output_json;
    last_error;
    compensation_attempts = Int32.to_int compensation_attempts;
    compensation_error;
    completed_at = parse_sqlite_ts_opt completed_at;
    compensated_at = parse_sqlite_ts_opt compensated_at;
    created_at = parse_sqlite_ts created_at;
    updated_at = parse_sqlite_ts updated_at;
  }

let pg_event_row_type =
  let open Caqti_type in
  t2
    (t4 int64 string string (option string))
    (t4 string (option string) (option ptime) ptime)

let sqlite_event_row_type =
  let open Caqti_type in
  t2
    (t4 int64 string string (option string))
    (t4 string (option string) (option string) string)

let event_of_pg_row
    ( (id, run_id, event_name, idempotency_key),
      (payload_json, consumed_by_step_key, consumed_at, created_at) ) =
  {
    id;
    run_id;
    event_name;
    idempotency_key;
    payload_json;
    consumed_by_step_key;
    consumed_at;
    created_at;
  }

let event_of_sqlite_row
    ( (id, run_id, event_name, idempotency_key),
      (payload_json, consumed_by_step_key, consumed_at, created_at) ) =
  {
    id;
    run_id;
    event_name;
    idempotency_key;
    payload_json;
    consumed_by_step_key;
    consumed_at = parse_sqlite_ts_opt consumed_at;
    created_at = parse_sqlite_ts created_at;
  }

let run_cols_pg =
  "id, workflow_name, workflow_version, idempotency_key, queue, status, \
   input_json::text, output_json::text, last_error, correlation_id, \
   traceparent, wake_at, waiting_event_name, waiting_step_key, \
   cancel_requested_at, started_at, completed_at, created_at, updated_at"

let run_cols_sqlite =
  "id, workflow_name, workflow_version, idempotency_key, queue, status, \
   input_json, output_json, last_error, correlation_id, traceparent, wake_at, \
   waiting_event_name, waiting_step_key, cancel_requested_at, started_at, \
   completed_at, created_at, updated_at"

let step_cols_pg =
  "id, run_id, step_key, step_kind, sequence_no, status, attempts, \
   max_attempts, has_compensation, output_json::text, last_error, \
   compensation_attempts, compensation_error, completed_at, compensated_at, \
   created_at, updated_at"

let step_cols_sqlite =
  "id, run_id, step_key, step_kind, sequence_no, status, attempts, \
   max_attempts, has_compensation, output_json, last_error, \
   compensation_attempts, compensation_error, completed_at, compensated_at, \
   created_at, updated_at"

let event_cols_pg =
  "id, run_id, event_name, idempotency_key, payload_json::text, \
   consumed_by_step_key, consumed_at, created_at"

let event_cols_sqlite =
  "id, run_id, event_name, idempotency_key, payload_json, \
   consumed_by_step_key, consumed_at, created_at"

(* Caqti requests: NOT registered at module top-level so baseline apps without
   0010_create_workflows still pass camavel db:check. Registered strictly via
   ensure_registered (). *)

let insert_run_pg_req =
  Caqti_request.Infix.(
    Caqti_type.(
      t2
        (t5 string string int32 string string)
        (t3 string (option string) (option string)))
    ->! pg_run_row_type
    @@ "INSERT INTO workflow_runs (id, workflow_name, workflow_version, \
        idempotency_key, queue, status, input_json, correlation_id, \
        traceparent) VALUES (?, ?, ?, ?, ?, 'pending', ?::jsonb, ?, ?) \
        RETURNING " ^ run_cols_pg)

let insert_run_sqlite_req =
  Caqti_request.Infix.(
    Caqti_type.(
      t2
        (t5 string string int32 string string)
        (t3 string (option string) (option string)))
    ->! sqlite_run_row_type
    @@ "INSERT INTO workflow_runs (id, workflow_name, workflow_version, \
        idempotency_key, queue, status, input_json, correlation_id, \
        traceparent) VALUES (?, ?, ?, ?, ?, 'pending', ?, ?, ?) RETURNING "
    ^ run_cols_sqlite)

let find_run_by_id_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->? pg_run_row_type)
    @@ "SELECT " ^ run_cols_pg ^ " FROM workflow_runs WHERE id = ?")

let lock_run_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->? pg_run_row_type)
    @@ "SELECT " ^ run_cols_pg ^ " FROM workflow_runs WHERE id = ? FOR UPDATE")

let find_run_by_id_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->? sqlite_run_row_type)
    @@ "SELECT " ^ run_cols_sqlite ^ " FROM workflow_runs WHERE id = ?")

let find_run_by_idem_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string string) ->? pg_run_row_type)
    @@ "SELECT " ^ run_cols_pg
    ^ " FROM workflow_runs WHERE workflow_name = ? AND idempotency_key = ?")

let find_run_by_idem_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string string) ->? sqlite_run_row_type)
    @@ "SELECT " ^ run_cols_sqlite
    ^ " FROM workflow_runs WHERE workflow_name = ? AND idempotency_key = ?")

let list_runs_pg_req =
  Caqti_request.Infix.(
    Caqti_type.(
      t5 (option string) (option string) (option string) (option string) int64)
    ->* pg_run_row_type
    @@ "SELECT " ^ run_cols_pg
    ^ " FROM workflow_runs WHERE (?::text IS NULL OR status = ?::text) AND \
       (?::text IS NULL OR workflow_name = ?::text) ORDER BY created_at DESC, \
       id DESC LIMIT ?")

let list_runs_sqlite_req =
  Caqti_request.Infix.(
    Caqti_type.(
      t5 (option string) (option string) (option string) (option string) int64)
    ->* sqlite_run_row_type
    @@ "SELECT " ^ run_cols_sqlite
    ^ " FROM workflow_runs WHERE (? IS NULL OR status = ?) AND (? IS NULL OR \
       workflow_name = ?) ORDER BY created_at DESC, id DESC LIMIT ?")

let list_steps_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->* pg_step_row_type)
    @@ "SELECT " ^ step_cols_pg
    ^ " FROM workflow_steps WHERE run_id = ? ORDER BY sequence_no ASC, id ASC")

let list_steps_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->* sqlite_step_row_type)
    @@ "SELECT " ^ step_cols_sqlite
    ^ " FROM workflow_steps WHERE run_id = ? ORDER BY sequence_no ASC, id ASC")

let find_step_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string string) ->? pg_step_row_type)
    @@ "SELECT " ^ step_cols_pg
    ^ " FROM workflow_steps WHERE run_id = ? AND step_key = ?")

let find_step_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string string) ->? sqlite_step_row_type)
    @@ "SELECT " ^ step_cols_sqlite
    ^ " FROM workflow_steps WHERE run_id = ? AND step_key = ?")

let list_events_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string int64) ->* pg_event_row_type)
    @@ "SELECT " ^ event_cols_pg
    ^ " FROM workflow_events WHERE run_id = ? ORDER BY id ASC LIMIT ?")

let list_events_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string int64) ->* sqlite_event_row_type)
    @@ "SELECT " ^ event_cols_sqlite
    ^ " FROM workflow_events WHERE run_id = ? ORDER BY id ASC LIMIT ?")

let mark_run_running_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t3 ptime ptime string) ->? Caqti_type.string)
    @@ "UPDATE workflow_runs SET status = 'running', started_at = \
        COALESCE(started_at, ?), wake_at = NULL, waiting_event_name = NULL, \
        waiting_step_key = NULL, updated_at = ? WHERE id = ? AND status IN \
        ('pending', 'running', 'sleeping', 'waiting_event') RETURNING id")

let mark_run_running_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t3 string string string) ->? Caqti_type.string)
    @@ "UPDATE workflow_runs SET status = 'running', started_at = \
        COALESCE(started_at, ?), wake_at = NULL, waiting_event_name = NULL, \
        waiting_step_key = NULL, updated_at = ? WHERE id = ? AND status IN \
        ('pending', 'running', 'sleeping', 'waiting_event') RETURNING id")

let mark_run_sleeping_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t4 ptime string ptime string) ->. Caqti_type.unit)
    @@ "UPDATE workflow_runs SET status = 'sleeping', wake_at = ?, \
        waiting_event_name = NULL, waiting_step_key = ?, updated_at = ? WHERE \
        id = ?")

let mark_run_sleeping_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t4 string string string string) ->. Caqti_type.unit)
    @@ "UPDATE workflow_runs SET status = 'sleeping', wake_at = ?, \
        waiting_event_name = NULL, waiting_step_key = ?, updated_at = ? WHERE \
        id = ?")

let mark_run_waiting_event_pg_req =
  Caqti_request.Infix.(
    Caqti_type.(t5 (option ptime) string string ptime string)
    ->. Caqti_type.unit
    @@ "UPDATE workflow_runs SET status = 'waiting_event', wake_at = ?, \
        waiting_event_name = ?, waiting_step_key = ?, updated_at = ? WHERE id \
        = ?")

let mark_run_waiting_event_sqlite_req =
  Caqti_request.Infix.(
    Caqti_type.(t5 (option string) string string string string)
    ->. Caqti_type.unit
    @@ "UPDATE workflow_runs SET status = 'waiting_event', wake_at = ?, \
        waiting_event_name = ?, waiting_step_key = ?, updated_at = ? WHERE id \
        = ?")

let mark_run_compensating_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t3 (option string) ptime string) ->. Caqti_type.unit)
    @@ "UPDATE workflow_runs SET status = 'compensating', last_error = \
        COALESCE(?::text, last_error), wake_at = NULL, waiting_event_name = \
        NULL, waiting_step_key = NULL, updated_at = ? WHERE id = ?")

let mark_run_compensating_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t3 (option string) string string) ->. Caqti_type.unit)
    @@ "UPDATE workflow_runs SET status = 'compensating', last_error = \
        COALESCE(?, last_error), wake_at = NULL, waiting_event_name = NULL, \
        waiting_step_key = NULL, updated_at = ? WHERE id = ?")

let mark_run_completed_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t4 string ptime ptime string) ->. Caqti_type.unit)
    @@ "UPDATE workflow_runs SET status = 'completed', output_json = ?::jsonb, \
        last_error = NULL, wake_at = NULL, waiting_event_name = NULL, \
        waiting_step_key = NULL, completed_at = ?, updated_at = ? WHERE id = ?")

let mark_run_completed_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t4 string string string string) ->. Caqti_type.unit)
    @@ "UPDATE workflow_runs SET status = 'completed', output_json = ?, \
        last_error = NULL, wake_at = NULL, waiting_event_name = NULL, \
        waiting_step_key = NULL, completed_at = ?, updated_at = ? WHERE id = ?")

let mark_run_terminal_pg_req =
  Caqti_request.Infix.(
    Caqti_type.(t5 string (option string) ptime ptime string)
    ->. Caqti_type.unit
    @@ "UPDATE workflow_runs SET status = ?, last_error = COALESCE(?::text, \
        last_error), wake_at = NULL, waiting_event_name = NULL, \
        waiting_step_key = NULL, completed_at = ?, updated_at = ? WHERE id = ?")

let mark_run_terminal_sqlite_req =
  Caqti_request.Infix.(
    Caqti_type.(t5 string (option string) string string string)
    ->. Caqti_type.unit
    @@ "UPDATE workflow_runs SET status = ?, last_error = COALESCE(?, \
        last_error), wake_at = NULL, waiting_event_name = NULL, \
        waiting_step_key = NULL, completed_at = ?, updated_at = ? WHERE id = ?")

let count_compensatable_steps_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->! Caqti_type.int64)
    @@ "SELECT COUNT(*) FROM workflow_steps WHERE run_id = ? AND \
        has_compensation = true AND status IN ('completed', 'compensating', \
        'compensation_failed')")

let count_compensatable_steps_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->! Caqti_type.int64)
    @@ "SELECT COUNT(*) FROM workflow_steps WHERE run_id = ? AND \
        has_compensation = 1 AND status IN ('completed', 'compensating', \
        'compensation_failed')")

let cancel_to_compensating_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t4 (option string) ptime ptime string) ->! pg_run_row_type)
    @@ "UPDATE workflow_runs SET status = 'compensating', last_error = \
        COALESCE(?::text, last_error), cancel_requested_at = \
        COALESCE(cancel_requested_at, ?), wake_at = NULL, waiting_event_name = \
        NULL, waiting_step_key = NULL, updated_at = ? WHERE id = ? RETURNING "
    ^ run_cols_pg)

let cancel_to_compensating_sqlite_req =
  Caqti_request.Infix.(
    Caqti_type.(t4 (option string) string string string)
    ->! sqlite_run_row_type
    @@ "UPDATE workflow_runs SET status = 'compensating', last_error = \
        COALESCE(?, last_error), cancel_requested_at = \
        COALESCE(cancel_requested_at, ?), wake_at = NULL, waiting_event_name = \
        NULL, waiting_step_key = NULL, updated_at = ? WHERE id = ? RETURNING "
    ^ run_cols_sqlite)

let cancel_to_cancelled_pg_req =
  Caqti_request.Infix.(
    Caqti_type.(t5 (option string) ptime ptime ptime string)
    ->! pg_run_row_type
    @@ "UPDATE workflow_runs SET status = 'cancelled', last_error = \
        COALESCE(?::text, last_error), cancel_requested_at = \
        COALESCE(cancel_requested_at, ?), wake_at = NULL, waiting_event_name = \
        NULL, waiting_step_key = NULL, completed_at = ?, updated_at = ? WHERE \
        id = ? RETURNING " ^ run_cols_pg)

let cancel_to_cancelled_sqlite_req =
  Caqti_request.Infix.(
    Caqti_type.(t5 (option string) string string string string)
    ->! sqlite_run_row_type
    @@ "UPDATE workflow_runs SET status = 'cancelled', last_error = \
        COALESCE(?, last_error), cancel_requested_at = \
        COALESCE(cancel_requested_at, ?), wake_at = NULL, waiting_event_name = \
        NULL, waiting_step_key = NULL, completed_at = ?, updated_at = ? WHERE \
        id = ? RETURNING " ^ run_cols_sqlite)

let reset_failed_steps_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 ptime string) ->. Caqti_type.unit)
    @@ "UPDATE workflow_steps SET status = 'running', attempts = 0, last_error \
        = NULL, updated_at = ? WHERE run_id = ? AND status = 'failed'")

let reset_failed_steps_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string string) ->. Caqti_type.unit)
    @@ "UPDATE workflow_steps SET status = 'running', attempts = 0, last_error \
        = NULL, updated_at = ? WHERE run_id = ? AND status = 'failed'")

let reset_comp_failed_steps_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 ptime string) ->. Caqti_type.unit)
    @@ "UPDATE workflow_steps SET status = 'completed', compensation_attempts \
        = 0, compensation_error = NULL, updated_at = ? WHERE run_id = ? AND \
        status = 'compensation_failed'")

let reset_comp_failed_steps_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string string) ->. Caqti_type.unit)
    @@ "UPDATE workflow_steps SET status = 'completed', compensation_attempts \
        = 0, compensation_error = NULL, updated_at = ? WHERE run_id = ? AND \
        status = 'compensation_failed'")

let reset_run_for_retry_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 ptime string) ->! pg_run_row_type)
    @@ "UPDATE workflow_runs SET status = 'running', last_error = NULL, \
        wake_at = NULL, waiting_event_name = NULL, waiting_step_key = NULL, \
        completed_at = NULL, updated_at = ? WHERE id = ? RETURNING "
    ^ run_cols_pg)

let reset_run_for_retry_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t2 string string) ->! sqlite_run_row_type)
    @@ "UPDATE workflow_runs SET status = 'running', last_error = NULL, \
        wake_at = NULL, waiting_event_name = NULL, waiting_step_key = NULL, \
        completed_at = NULL, updated_at = ? WHERE id = ? RETURNING "
    ^ run_cols_sqlite)

let next_step_seq_req =
  Caqti_request.Infix.(
    (Caqti_type.string ->! Caqti_type.int32)
    @@ "SELECT COALESCE(MAX(sequence_no), 0) + 1 FROM workflow_steps WHERE \
        run_id = ?")

let insert_step_pg_req =
  Caqti_request.Infix.(
    Caqti_type.(t2 (t4 string string string int32) (t4 int32 bool ptime ptime))
    ->! pg_step_row_type
    @@ "INSERT INTO workflow_steps (run_id, step_key, step_kind, sequence_no, \
        status, attempts, max_attempts, has_compensation, created_at, \
        updated_at) VALUES (?, ?, ?, ?, 'running', 1, ?, ?, ?, ?) RETURNING "
    ^ step_cols_pg)

let insert_step_sqlite_req =
  Caqti_request.Infix.(
    Caqti_type.(t2 (t4 string string string int32) (t4 int32 int string string))
    ->! sqlite_step_row_type
    @@ "INSERT INTO workflow_steps (run_id, step_key, step_kind, sequence_no, \
        status, attempts, max_attempts, has_compensation, created_at, \
        updated_at) VALUES (?, ?, ?, ?, 'running', 1, ?, ?, ?, ?) RETURNING "
    ^ step_cols_sqlite)

let bump_step_started_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t5 int32 bool ptime string string) ->! pg_step_row_type)
    @@ "UPDATE workflow_steps SET status = 'running', attempts = attempts + 1, \
        max_attempts = ?, has_compensation = ?, updated_at = ? WHERE run_id = \
        ? AND step_key = ? RETURNING " ^ step_cols_pg)

let bump_step_started_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t5 int32 int string string string) ->! sqlite_step_row_type)
    @@ "UPDATE workflow_steps SET status = 'running', attempts = attempts + 1, \
        max_attempts = ?, has_compensation = ?, updated_at = ? WHERE run_id = \
        ? AND step_key = ? RETURNING " ^ step_cols_sqlite)

let complete_step_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t5 string ptime ptime string string) ->! pg_step_row_type)
    @@ "UPDATE workflow_steps SET status = 'completed', output_json = \
        ?::jsonb, last_error = NULL, completed_at = ?, updated_at = ? WHERE \
        run_id = ? AND step_key = ? RETURNING " ^ step_cols_pg)

let complete_step_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t5 string string string string string) ->! sqlite_step_row_type)
    @@ "UPDATE workflow_steps SET status = 'completed', output_json = ?, \
        last_error = NULL, completed_at = ?, updated_at = ? WHERE run_id = ? \
        AND step_key = ? RETURNING " ^ step_cols_sqlite)

let fail_step_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t5 string string ptime string string) ->! pg_step_row_type)
    @@ "UPDATE workflow_steps SET status = ?, last_error = ?, updated_at = ? \
        WHERE run_id = ? AND step_key = ? RETURNING " ^ step_cols_pg)

let fail_step_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t5 string string string string string) ->! sqlite_step_row_type)
    @@ "UPDATE workflow_steps SET status = ?, last_error = ?, updated_at = ? \
        WHERE run_id = ? AND step_key = ? RETURNING " ^ step_cols_sqlite)

let park_step_waiting_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t4 (option string) ptime string string) ->! pg_step_row_type)
    @@ "UPDATE workflow_steps SET status = 'waiting', output_json = \
        COALESCE(?::jsonb, output_json), updated_at = ? WHERE run_id = ? AND \
        step_key = ? RETURNING " ^ step_cols_pg)

let park_step_waiting_sqlite_req =
  Caqti_request.Infix.(
    Caqti_type.(t4 (option string) string string string)
    ->! sqlite_step_row_type
    @@ "UPDATE workflow_steps SET status = 'waiting', output_json = \
        COALESCE(?, output_json), updated_at = ? WHERE run_id = ? AND step_key \
        = ? RETURNING " ^ step_cols_sqlite)

let step_comp_start_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t3 ptime string string) ->! pg_step_row_type)
    @@ "UPDATE workflow_steps SET status = 'compensating', \
        compensation_attempts = compensation_attempts + 1, updated_at = ? \
        WHERE run_id = ? AND step_key = ? RETURNING " ^ step_cols_pg)

let step_comp_start_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t3 string string string) ->! sqlite_step_row_type)
    @@ "UPDATE workflow_steps SET status = 'compensating', \
        compensation_attempts = compensation_attempts + 1, updated_at = ? \
        WHERE run_id = ? AND step_key = ? RETURNING " ^ step_cols_sqlite)

let step_comp_done_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t4 ptime ptime string string) ->! pg_step_row_type)
    @@ "UPDATE workflow_steps SET status = 'compensated', compensation_error = \
        NULL, compensated_at = ?, updated_at = ? WHERE run_id = ? AND step_key \
        = ? RETURNING " ^ step_cols_pg)

let step_comp_done_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t4 string string string string) ->! sqlite_step_row_type)
    @@ "UPDATE workflow_steps SET status = 'compensated', compensation_error = \
        NULL, compensated_at = ?, updated_at = ? WHERE run_id = ? AND step_key \
        = ? RETURNING " ^ step_cols_sqlite)

let step_comp_failed_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t4 (option string) ptime string string) ->! pg_step_row_type)
    @@ "UPDATE workflow_steps SET status = 'compensation_failed', \
        compensation_error = ?::text, updated_at = ? WHERE run_id = ? AND \
        step_key = ? RETURNING " ^ step_cols_pg)

let step_comp_failed_sqlite_req =
  Caqti_request.Infix.(
    Caqti_type.(t4 (option string) string string string)
    ->! sqlite_step_row_type
    @@ "UPDATE workflow_steps SET status = 'compensation_failed', \
        compensation_error = ?, updated_at = ? WHERE run_id = ? AND step_key = \
        ? RETURNING " ^ step_cols_sqlite)

let insert_event_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t4 string string (option string) string) ->! pg_event_row_type)
    @@ "INSERT INTO workflow_events (run_id, event_name, idempotency_key, \
        payload_json) VALUES (?, ?, ?, ?::jsonb) RETURNING " ^ event_cols_pg)

let insert_event_sqlite_req =
  Caqti_request.Infix.(
    Caqti_type.(t4 string string (option string) string)
    ->! sqlite_event_row_type
    @@ "INSERT INTO workflow_events (run_id, event_name, idempotency_key, \
        payload_json) VALUES (?, ?, ?, ?) RETURNING " ^ event_cols_sqlite)

let find_event_by_idem_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t3 string string string) ->? pg_event_row_type)
    @@ "SELECT " ^ event_cols_pg
    ^ " FROM workflow_events WHERE run_id = ? AND event_name = ? AND \
       idempotency_key = ?")

let find_event_by_idem_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t3 string string string) ->? sqlite_event_row_type)
    @@ "SELECT " ^ event_cols_sqlite
    ^ " FROM workflow_events WHERE run_id = ? AND event_name = ? AND \
       idempotency_key = ?")

let claim_next_event_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.(t4 string string string ptime) ->? pg_event_row_type)
    @@ "WITH next_ev AS (SELECT id FROM workflow_events WHERE run_id = ? AND \
        event_name = ? AND consumed_by_step_key IS NULL ORDER BY id ASC LIMIT \
        1 FOR UPDATE SKIP LOCKED) UPDATE workflow_events AS e SET \
        consumed_by_step_key = ?, consumed_at = ? FROM next_ev WHERE e.id = \
        next_ev.id RETURNING e.id, e.run_id, e.event_name, e.idempotency_key, \
        e.payload_json::text, e.consumed_by_step_key, e.consumed_at, \
        e.created_at")

let claim_next_event_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.(t4 string string string string) ->? sqlite_event_row_type)
    @@ "UPDATE workflow_events SET consumed_by_step_key = ?, consumed_at = ? \
        WHERE id = (SELECT id FROM workflow_events WHERE run_id = ? AND \
        event_name = ? AND consumed_by_step_key IS NULL ORDER BY id ASC LIMIT \
        1) RETURNING " ^ event_cols_sqlite)

let ensure_registered () =
  let module_path = "packages/camavel_db/workflow_store.ml" in
  let reg dialects name req =
    ignore (Query_registry.register ~dialects ~name ~module_path req)
  in
  reg `Postgres_only "Camavel_db.Workflow_store.insert_run_pg" insert_run_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.insert_run_sqlite"
    insert_run_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.find_run_by_id_pg"
    find_run_by_id_pg_req;
  reg `Postgres_only "Camavel_db.Workflow_store.lock_run_pg" lock_run_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.find_run_by_id_sqlite"
    find_run_by_id_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.find_run_by_idem_pg"
    find_run_by_idem_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.find_run_by_idem_sqlite"
    find_run_by_idem_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.list_runs_pg" list_runs_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.list_runs_sqlite"
    list_runs_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.list_steps_pg" list_steps_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.list_steps_sqlite"
    list_steps_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.find_step_pg" find_step_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.find_step_sqlite"
    find_step_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.list_events_pg"
    list_events_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.list_events_sqlite"
    list_events_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.mark_run_running_pg"
    mark_run_running_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.mark_run_running_sqlite"
    mark_run_running_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.mark_run_sleeping_pg"
    mark_run_sleeping_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.mark_run_sleeping_sqlite"
    mark_run_sleeping_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.mark_run_waiting_event_pg"
    mark_run_waiting_event_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.mark_run_waiting_event_sqlite"
    mark_run_waiting_event_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.mark_run_compensating_pg"
    mark_run_compensating_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.mark_run_compensating_sqlite"
    mark_run_compensating_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.mark_run_completed_pg"
    mark_run_completed_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.mark_run_completed_sqlite"
    mark_run_completed_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.mark_run_terminal_pg"
    mark_run_terminal_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.mark_run_terminal_sqlite"
    mark_run_terminal_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.count_compensatable_steps_pg"
    count_compensatable_steps_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.count_compensatable_steps_sqlite"
    count_compensatable_steps_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.cancel_to_compensating_pg"
    cancel_to_compensating_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.cancel_to_compensating_sqlite"
    cancel_to_compensating_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.cancel_to_cancelled_pg"
    cancel_to_cancelled_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.cancel_to_cancelled_sqlite"
    cancel_to_cancelled_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.reset_failed_steps_pg"
    reset_failed_steps_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.reset_failed_steps_sqlite"
    reset_failed_steps_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.reset_comp_failed_steps_pg"
    reset_comp_failed_steps_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.reset_comp_failed_steps_sqlite"
    reset_comp_failed_steps_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.reset_run_for_retry_pg"
    reset_run_for_retry_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.reset_run_for_retry_sqlite"
    reset_run_for_retry_sqlite_req;
  reg `Both "Camavel_db.Workflow_store.next_step_seq" next_step_seq_req;
  reg `Postgres_only "Camavel_db.Workflow_store.insert_step_pg"
    insert_step_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.insert_step_sqlite"
    insert_step_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.bump_step_started_pg"
    bump_step_started_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.bump_step_started_sqlite"
    bump_step_started_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.complete_step_pg"
    complete_step_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.complete_step_sqlite"
    complete_step_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.fail_step_pg" fail_step_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.fail_step_sqlite"
    fail_step_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.park_step_waiting_pg"
    park_step_waiting_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.park_step_waiting_sqlite"
    park_step_waiting_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.step_comp_start_pg"
    step_comp_start_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.step_comp_start_sqlite"
    step_comp_start_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.step_comp_done_pg"
    step_comp_done_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.step_comp_done_sqlite"
    step_comp_done_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.step_comp_failed_pg"
    step_comp_failed_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.step_comp_failed_sqlite"
    step_comp_failed_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.insert_event_pg"
    insert_event_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.insert_event_sqlite"
    insert_event_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.find_event_by_idem_pg"
    find_event_by_idem_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.find_event_by_idem_sqlite"
    find_event_by_idem_sqlite_req;
  reg `Postgres_only "Camavel_db.Workflow_store.claim_next_event_pg"
    claim_next_event_pg_req;
  reg `Sqlite_only "Camavel_db.Workflow_store.claim_next_event_sqlite"
    claim_next_event_sqlite_req

let find_run_tx tx ~id =
  match Tx.dialect tx with
  | Dialect.Postgres ->
      Option.map run_of_pg_row
        (Query.find_opt ~name:"Workflow_store.find_run" tx lock_run_pg_req id)
  | Dialect.Sqlite ->
      Option.map run_of_sqlite_row
        (Query.find_opt ~name:"Workflow_store.find_run" tx
           find_run_by_id_sqlite_req id)

let find_run pool ~id =
  match Pool.dialect pool with
  | Dialect.Postgres ->
      Option.map run_of_pg_row
        (Query.On_pool.find_opt ~name:"Workflow_store.find_run" pool
           find_run_by_id_pg_req id)
  | Dialect.Sqlite ->
      Option.map run_of_sqlite_row
        (Query.On_pool.find_opt ~name:"Workflow_store.find_run" pool
           find_run_by_id_sqlite_req id)

let find_run_by_idem_tx tx ~workflow_name ~idempotency_key =
  match Tx.dialect tx with
  | Dialect.Postgres ->
      Option.map run_of_pg_row
        (Query.find_opt ~name:"Workflow_store.find_run_by_idem" tx
           find_run_by_idem_pg_req
           (workflow_name, idempotency_key))
  | Dialect.Sqlite ->
      Option.map run_of_sqlite_row
        (Query.find_opt ~name:"Workflow_store.find_run_by_idem" tx
           find_run_by_idem_sqlite_req
           (workflow_name, idempotency_key))

let create_run tx ~id ~workflow_name ~workflow_version ~idempotency_key ~queue
    ~input_json ~trace_context =
  let correlation_id =
    Option.map (fun (tc : Trace_context.t) -> tc.correlation_id) trace_context
  in
  let traceparent = Option.map Trace_context.format_traceparent trace_context in
  let params =
    ( (id, workflow_name, Int32.of_int workflow_version, idempotency_key, queue),
      (input_json, correlation_id, traceparent) )
  in
  let res =
    Tx.savepoint_on_unique tx ~constraint_:"workflow_runs_name_idem_key"
      ~sqlite_columns:
        [ "workflow_runs.workflow_name"; "workflow_runs.idempotency_key" ]
      (fun () -> `Duplicate)
      (fun inner_tx ->
        let row =
          match Tx.dialect inner_tx with
          | Dialect.Postgres ->
              run_of_pg_row
                (Query.find ~name:"Workflow_store.create_run" inner_tx
                   insert_run_pg_req params)
          | Dialect.Sqlite ->
              run_of_sqlite_row
                (Query.find ~name:"Workflow_store.create_run" inner_tx
                   insert_run_sqlite_req params)
        in
        Ok row)
  in
  match res with
  | Ok row -> Created row
  | Error `Duplicate -> (
      match find_run_by_idem_tx tx ~workflow_name ~idempotency_key with
      | Some existing -> Existing existing
      | None ->
          failwith
            (Printf.sprintf
               "Workflow_store.create_run: unique conflict on (%s, %s) but row \
                could not be reloaded"
               workflow_name idempotency_key))

let clamp_limit ?(default = 50) limit_opt =
  let raw = Option.value limit_opt ~default in
  Int64.of_int (max 1 (min 500 raw))

let list_runs pool ?status ?workflow_name ?limit () =
  let status_s = Option.map run_status_to_string status in
  let lim = clamp_limit ~default:50 limit in
  let params = (status_s, status_s, workflow_name, workflow_name, lim) in
  match Pool.dialect pool with
  | Dialect.Postgres ->
      List.map run_of_pg_row
        (Query.On_pool.collect_list ~name:"Workflow_store.list_runs" pool
           list_runs_pg_req params)
  | Dialect.Sqlite ->
      List.map run_of_sqlite_row
        (Query.On_pool.collect_list ~name:"Workflow_store.list_runs" pool
           list_runs_sqlite_req params)

let list_steps_tx tx ~run_id =
  match Tx.dialect tx with
  | Dialect.Postgres ->
      List.map step_of_pg_row
        (Query.collect_list ~name:"Workflow_store.list_steps" tx
           list_steps_pg_req run_id)
  | Dialect.Sqlite ->
      List.map step_of_sqlite_row
        (Query.collect_list ~name:"Workflow_store.list_steps" tx
           list_steps_sqlite_req run_id)

let list_steps pool ~run_id =
  match Pool.dialect pool with
  | Dialect.Postgres ->
      List.map step_of_pg_row
        (Query.On_pool.collect_list ~name:"Workflow_store.list_steps" pool
           list_steps_pg_req run_id)
  | Dialect.Sqlite ->
      List.map step_of_sqlite_row
        (Query.On_pool.collect_list ~name:"Workflow_store.list_steps" pool
           list_steps_sqlite_req run_id)

let find_step_tx tx ~run_id ~step_key =
  match Tx.dialect tx with
  | Dialect.Postgres ->
      Option.map step_of_pg_row
        (Query.find_opt ~name:"Workflow_store.find_step" tx find_step_pg_req
           (run_id, step_key))
  | Dialect.Sqlite ->
      Option.map step_of_sqlite_row
        (Query.find_opt ~name:"Workflow_store.find_step" tx find_step_sqlite_req
           (run_id, step_key))

let list_events pool ~run_id ?limit () =
  let lim = clamp_limit ~default:100 limit in
  match Pool.dialect pool with
  | Dialect.Postgres ->
      List.map event_of_pg_row
        (Query.On_pool.collect_list ~name:"Workflow_store.list_events" pool
           list_events_pg_req (run_id, lim))
  | Dialect.Sqlite ->
      List.map event_of_sqlite_row
        (Query.On_pool.collect_list ~name:"Workflow_store.list_events" pool
           list_events_sqlite_req (run_id, lim))

let mark_run_running_tx tx ~run_id ~now =
  let updated =
    match Tx.dialect tx with
    | Dialect.Postgres ->
        Query.find_opt ~name:"Workflow_store.mark_run_running" tx
          mark_run_running_pg_req (now, now, run_id)
    | Dialect.Sqlite ->
        let ts = rfc3339_ms now in
        Query.find_opt ~name:"Workflow_store.mark_run_running" tx
          mark_run_running_sqlite_req (ts, ts, run_id)
  in
  Option.is_some updated

let mark_run_sleeping_tx tx ~run_id ~step_key ~wake_at ~now =
  match Tx.dialect tx with
  | Dialect.Postgres ->
      Query.exec ~name:"Workflow_store.mark_run_sleeping" tx
        mark_run_sleeping_pg_req
        (wake_at, step_key, now, run_id)
  | Dialect.Sqlite ->
      Query.exec ~name:"Workflow_store.mark_run_sleeping" tx
        mark_run_sleeping_sqlite_req
        (rfc3339_ms wake_at, step_key, rfc3339_ms now, run_id)

let mark_run_waiting_event_tx tx ~run_id ~step_key ~event_name ~wake_at ~now =
  match Tx.dialect tx with
  | Dialect.Postgres ->
      Query.exec ~name:"Workflow_store.mark_run_waiting_event" tx
        mark_run_waiting_event_pg_req
        (wake_at, event_name, step_key, now, run_id)
  | Dialect.Sqlite ->
      Query.exec ~name:"Workflow_store.mark_run_waiting_event" tx
        mark_run_waiting_event_sqlite_req
        ( Option.map rfc3339_ms wake_at,
          event_name,
          step_key,
          rfc3339_ms now,
          run_id )

let mark_run_compensating_tx tx ~run_id ~error ~now =
  match Tx.dialect tx with
  | Dialect.Postgres ->
      Query.exec ~name:"Workflow_store.mark_run_compensating" tx
        mark_run_compensating_pg_req (error, now, run_id)
  | Dialect.Sqlite ->
      Query.exec ~name:"Workflow_store.mark_run_compensating" tx
        mark_run_compensating_sqlite_req
        (error, rfc3339_ms now, run_id)

let mark_run_completed_tx tx ~run_id ~output_json ~now =
  match Tx.dialect tx with
  | Dialect.Postgres ->
      Query.exec ~name:"Workflow_store.mark_run_completed" tx
        mark_run_completed_pg_req
        (output_json, now, now, run_id)
  | Dialect.Sqlite ->
      let ts = rfc3339_ms now in
      Query.exec ~name:"Workflow_store.mark_run_completed" tx
        mark_run_completed_sqlite_req
        (output_json, ts, ts, run_id)

let mark_run_terminal_tx tx ~run_id ~status ~error ~now =
  let status_s =
    match status with
    | `Compensated -> "compensated"
    | `Failed -> "failed"
    | `Cancelled -> "cancelled"
  in
  match Tx.dialect tx with
  | Dialect.Postgres ->
      Query.exec ~name:"Workflow_store.mark_run_terminal" tx
        mark_run_terminal_pg_req
        (status_s, error, now, now, run_id)
  | Dialect.Sqlite ->
      let ts = rfc3339_ms now in
      Query.exec ~name:"Workflow_store.mark_run_terminal" tx
        mark_run_terminal_sqlite_req
        (status_s, error, ts, ts, run_id)

let request_cancel_tx tx ~run_id ~reason ~now =
  match find_run_tx tx ~id:run_id with
  | None -> `Not_found
  | Some run when is_terminal_status run.status -> `Already_terminal run
  | Some _run ->
      let comp_count =
        match Tx.dialect tx with
        | Dialect.Postgres ->
            Query.find ~name:"Workflow_store.count_compensatable_steps" tx
              count_compensatable_steps_pg_req run_id
        | Dialect.Sqlite ->
            Query.find ~name:"Workflow_store.count_compensatable_steps" tx
              count_compensatable_steps_sqlite_req run_id
      in
      let updated =
        if Int64.compare comp_count 0L > 0 then
          match Tx.dialect tx with
          | Dialect.Postgres ->
              run_of_pg_row
                (Query.find ~name:"Workflow_store.cancel_to_compensating" tx
                   cancel_to_compensating_pg_req (reason, now, now, run_id))
          | Dialect.Sqlite ->
              let ts = rfc3339_ms now in
              run_of_sqlite_row
                (Query.find ~name:"Workflow_store.cancel_to_compensating" tx
                   cancel_to_compensating_sqlite_req (reason, ts, ts, run_id))
        else
          match Tx.dialect tx with
          | Dialect.Postgres ->
              run_of_pg_row
                (Query.find ~name:"Workflow_store.cancel_to_cancelled" tx
                   cancel_to_cancelled_pg_req
                   (reason, now, now, now, run_id))
          | Dialect.Sqlite ->
              let ts = rfc3339_ms now in
              run_of_sqlite_row
                (Query.find ~name:"Workflow_store.cancel_to_cancelled" tx
                   cancel_to_cancelled_sqlite_req
                   (reason, ts, ts, ts, run_id))
      in
      `Updated updated

let rollback_started (st : step_record) =
  match st.status with
  | Step_compensating | Step_compensated | Step_compensation_failed -> true
  | Step_running | Step_completed | Step_failed | Step_waiting -> false

let reset_failed_for_retry_tx tx ~run_id ~now =
  match find_run_tx tx ~id:run_id with
  | None -> `Not_found
  | Some run when run.status <> Failed -> `Not_failed run
  | Some run ->
      let resume_rollback =
        List.exists rollback_started (list_steps_tx tx ~run_id)
      in
      let reset_steps ~name pg sqlite =
        match Tx.dialect tx with
        | Dialect.Postgres -> Query.exec ~name tx pg (now, run_id)
        | Dialect.Sqlite -> Query.exec ~name tx sqlite (rfc3339_ms now, run_id)
      in
      if not resume_rollback then
        reset_steps ~name:"Workflow_store.reset_failed_steps"
          reset_failed_steps_pg_req reset_failed_steps_sqlite_req;
      reset_steps ~name:"Workflow_store.reset_comp_failed_steps"
        reset_comp_failed_steps_pg_req reset_comp_failed_steps_sqlite_req;
      let updated =
        match Tx.dialect tx with
        | Dialect.Postgres ->
            run_of_pg_row
              (Query.find ~name:"Workflow_store.reset_run_for_retry" tx
                 reset_run_for_retry_pg_req (now, run_id))
        | Dialect.Sqlite ->
            run_of_sqlite_row
              (Query.find ~name:"Workflow_store.reset_run_for_retry" tx
                 reset_run_for_retry_sqlite_req
                 (rfc3339_ms now, run_id))
      in
      if resume_rollback then (
        mark_run_compensating_tx tx ~run_id ~error:run.last_error ~now;
        `Ready (Option.value (find_run_tx tx ~id:run_id) ~default:updated))
      else `Ready updated

let upsert_step_started_tx tx ~run_id ~step_key ~step_kind ~max_attempts
    ~has_compensation ~now =
  let max_att = Int32.of_int (max 1 max_attempts) in
  match find_step_tx tx ~run_id ~step_key with
  | None -> (
      let next_seq =
        Query.find ~name:"Workflow_store.next_step_seq" tx next_step_seq_req
          run_id
      in
      let kind_s = step_kind_to_string step_kind in
      match Tx.dialect tx with
      | Dialect.Postgres ->
          step_of_pg_row
            (Query.find ~name:"Workflow_store.insert_step" tx insert_step_pg_req
               ( (run_id, step_key, kind_s, next_seq),
                 (max_att, has_compensation, now, now) ))
      | Dialect.Sqlite ->
          let ts = rfc3339_ms now in
          let has_comp_i = if has_compensation then 1 else 0 in
          step_of_sqlite_row
            (Query.find ~name:"Workflow_store.insert_step" tx
               insert_step_sqlite_req
               ( (run_id, step_key, kind_s, next_seq),
                 (max_att, has_comp_i, ts, ts) )))
  | Some _ -> (
      match Tx.dialect tx with
      | Dialect.Postgres ->
          step_of_pg_row
            (Query.find ~name:"Workflow_store.bump_step_started" tx
               bump_step_started_pg_req
               (max_att, has_compensation, now, run_id, step_key))
      | Dialect.Sqlite ->
          let ts = rfc3339_ms now in
          let has_comp_i = if has_compensation then 1 else 0 in
          step_of_sqlite_row
            (Query.find ~name:"Workflow_store.bump_step_started" tx
               bump_step_started_sqlite_req
               (max_att, has_comp_i, ts, run_id, step_key)))

let complete_step_tx tx ~run_id ~step_key ~output_json ~now =
  match Tx.dialect tx with
  | Dialect.Postgres ->
      step_of_pg_row
        (Query.find ~name:"Workflow_store.complete_step" tx complete_step_pg_req
           (output_json, now, now, run_id, step_key))
  | Dialect.Sqlite ->
      let ts = rfc3339_ms now in
      step_of_sqlite_row
        (Query.find ~name:"Workflow_store.complete_step" tx
           complete_step_sqlite_req
           (output_json, ts, ts, run_id, step_key))

let fail_step_tx tx ~run_id ~step_key ~error ~terminal ~now =
  let status_s = if terminal then "failed" else "running" in
  match Tx.dialect tx with
  | Dialect.Postgres ->
      step_of_pg_row
        (Query.find ~name:"Workflow_store.fail_step" tx fail_step_pg_req
           (status_s, error, now, run_id, step_key))
  | Dialect.Sqlite ->
      let ts = rfc3339_ms now in
      step_of_sqlite_row
        (Query.find ~name:"Workflow_store.fail_step" tx fail_step_sqlite_req
           (status_s, error, ts, run_id, step_key))

let park_step_waiting_tx tx ~run_id ~step_key ~output_json ~now =
  match Tx.dialect tx with
  | Dialect.Postgres ->
      step_of_pg_row
        (Query.find ~name:"Workflow_store.park_step_waiting" tx
           park_step_waiting_pg_req
           (output_json, now, run_id, step_key))
  | Dialect.Sqlite ->
      let ts = rfc3339_ms now in
      step_of_sqlite_row
        (Query.find ~name:"Workflow_store.park_step_waiting" tx
           park_step_waiting_sqlite_req
           (output_json, ts, run_id, step_key))

let update_step_compensation_tx tx ~run_id ~step_key ~status ~error ~now =
  match status with
  | `Compensating -> (
      match Tx.dialect tx with
      | Dialect.Postgres ->
          step_of_pg_row
            (Query.find ~name:"Workflow_store.step_comp_start" tx
               step_comp_start_pg_req (now, run_id, step_key))
      | Dialect.Sqlite ->
          step_of_sqlite_row
            (Query.find ~name:"Workflow_store.step_comp_start" tx
               step_comp_start_sqlite_req
               (rfc3339_ms now, run_id, step_key)))
  | `Compensated -> (
      match Tx.dialect tx with
      | Dialect.Postgres ->
          step_of_pg_row
            (Query.find ~name:"Workflow_store.step_comp_done" tx
               step_comp_done_pg_req
               (now, now, run_id, step_key))
      | Dialect.Sqlite ->
          let ts = rfc3339_ms now in
          step_of_sqlite_row
            (Query.find ~name:"Workflow_store.step_comp_done" tx
               step_comp_done_sqlite_req (ts, ts, run_id, step_key)))
  | `Compensation_failed -> (
      match Tx.dialect tx with
      | Dialect.Postgres ->
          step_of_pg_row
            (Query.find ~name:"Workflow_store.step_comp_failed" tx
               step_comp_failed_pg_req
               (error, now, run_id, step_key))
      | Dialect.Sqlite ->
          step_of_sqlite_row
            (Query.find ~name:"Workflow_store.step_comp_failed" tx
               step_comp_failed_sqlite_req
               (error, rfc3339_ms now, run_id, step_key)))

let find_event_by_idem_tx tx ~run_id ~event_name ~idempotency_key =
  match Tx.dialect tx with
  | Dialect.Postgres ->
      Option.map event_of_pg_row
        (Query.find_opt ~name:"Workflow_store.find_event_by_idem" tx
           find_event_by_idem_pg_req
           (run_id, event_name, idempotency_key))
  | Dialect.Sqlite ->
      Option.map event_of_sqlite_row
        (Query.find_opt ~name:"Workflow_store.find_event_by_idem" tx
           find_event_by_idem_sqlite_req
           (run_id, event_name, idempotency_key))

let record_event_tx tx ~run_id ~event_name ~idempotency_key ~payload_json =
  match idempotency_key with
  | None ->
      let ev =
        match Tx.dialect tx with
        | Dialect.Postgres ->
            event_of_pg_row
              (Query.find ~name:"Workflow_store.insert_event" tx
                 insert_event_pg_req
                 (run_id, event_name, None, payload_json))
        | Dialect.Sqlite ->
            event_of_sqlite_row
              (Query.find ~name:"Workflow_store.insert_event" tx
                 insert_event_sqlite_req
                 (run_id, event_name, None, payload_json))
      in
      `Recorded ev
  | Some idem -> (
      let res =
        Tx.savepoint_on_unique tx ~constraint_:"workflow_events_idem_uniq"
          ~sqlite_columns:
            [
              "workflow_events.run_id";
              "workflow_events.event_name";
              "workflow_events.idempotency_key";
            ]
          (fun () -> `Duplicate)
          (fun inner_tx ->
            let ev =
              match Tx.dialect inner_tx with
              | Dialect.Postgres ->
                  event_of_pg_row
                    (Query.find ~name:"Workflow_store.insert_event" inner_tx
                       insert_event_pg_req
                       (run_id, event_name, Some idem, payload_json))
              | Dialect.Sqlite ->
                  event_of_sqlite_row
                    (Query.find ~name:"Workflow_store.insert_event" inner_tx
                       insert_event_sqlite_req
                       (run_id, event_name, Some idem, payload_json))
            in
            Ok ev)
      in
      match res with
      | Ok ev -> `Recorded ev
      | Error `Duplicate -> (
          match
            find_event_by_idem_tx tx ~run_id ~event_name ~idempotency_key:idem
          with
          | Some existing -> `Duplicate existing
          | None ->
              failwith
                (Printf.sprintf
                   "Workflow_store.record_event_tx: unique conflict on (%s, \
                    %s, %s) but row could not be reloaded"
                   run_id event_name idem)))

let claim_next_event_tx tx ~run_id ~event_name ~step_key ~now =
  match Tx.dialect tx with
  | Dialect.Postgres ->
      Option.map event_of_pg_row
        (Query.find_opt ~name:"Workflow_store.claim_next_event" tx
           claim_next_event_pg_req
           (run_id, event_name, step_key, now))
  | Dialect.Sqlite ->
      Option.map event_of_sqlite_row
        (Query.find_opt ~name:"Workflow_store.claim_next_event" tx
           claim_next_event_sqlite_req
           (step_key, rfc3339_ms now, run_id, event_name))
