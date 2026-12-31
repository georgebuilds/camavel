type backoff =
  | Fixed of float
  | Exponential of { base_s : float; max_s : float; jitter : bool }

type upcaster = Yojson.Safe.t -> (Yojson.Safe.t, string) result

type 'a spec = {
  name : string;
  queue : string;
  payload_version : int;
  upcasters : (int * upcaster) list;
  contract : 'a Camavel_shared.Contract.t;
  encode_json : 'a -> Yojson.Safe.t;
  decode_json : Yojson.Safe.t -> ('a, string) result;
  max_attempts : int;
  lease_s : float;
  backoff : backoff;
  handler : Pool.t -> 'a -> (unit, string) result;
}

type job_record = {
  id : int64;
  queue : string;
  job_name : string;
  payload_version : int;
  payload_json : string;
  attempts : int;
  max_attempts : int;
  available_at : Ptime.t;
  leased_until : Ptime.t option;
  leased_by : string option;
  created_at : Ptime.t;
}

type decode_failure =
  | Invalid_json of string
  | Unsupported_future_version of { stored : int; current : int }
  | Missing_upcaster of { from_version : int; target_version : int }
  | Upcaster_failed of { from_version : int; reason : string }
  | Decode_failed of string

let pp_decode_failure fmt = function
  | Invalid_json msg -> Format.fprintf fmt "Invalid job payload JSON: %s" msg
  | Unsupported_future_version { stored; current } ->
      Format.fprintf fmt
        "Unsupported future payload version %d (current spec version is %d)"
        stored current
  | Missing_upcaster { from_version; target_version } ->
      Format.fprintf fmt
        "Missing payload upcaster from version %d toward target version %d"
        from_version target_version
  | Upcaster_failed { from_version; reason } ->
      Format.fprintf fmt "Payload upcaster from version %d failed: %s"
        from_version reason
  | Decode_failed msg ->
      Format.fprintf fmt "Failed to decode job payload: %s" msg

let decode_failure_to_string err = Format.asprintf "%a" pp_decode_failure err

let validate_queue_name q =
  let len = String.length q in
  if len = 0 || len > 64 then
    invalid_arg
      (Printf.sprintf
         "Camavel_db.Jobs: invalid queue name %S (must match \
          ^[a-z0-9][a-z0-9_-]{0,63}$)"
         q);
  let is_start = function 'a' .. 'z' | '0' .. '9' -> true | _ -> false in
  let is_rest = function
    | 'a' .. 'z' | '0' .. '9' | '_' | '-' -> true
    | _ -> false
  in
  if not (is_start q.[0]) then
    invalid_arg
      (Printf.sprintf
         "Camavel_db.Jobs: invalid queue name %S (must match \
          ^[a-z0-9][a-z0-9_-]{0,63}$)"
         q);
  for i = 1 to len - 1 do
    if not (is_rest q.[i]) then
      invalid_arg
        (Printf.sprintf
           "Camavel_db.Jobs: invalid queue name %S (must match \
            ^[a-z0-9][a-z0-9_-]{0,63}$)"
           q)
  done

let validate_spec (spec : 'a spec) =
  if String.length (String.trim spec.name) = 0 then
    invalid_arg "Camavel_db.Jobs: job spec name must not be empty";
  validate_queue_name spec.queue;
  if spec.payload_version < 1 then
    invalid_arg
      (Printf.sprintf
         "Camavel_db.Jobs: payload_version must be >= 1 for %S (got %d)"
         spec.name spec.payload_version);
  if spec.max_attempts < 1 then
    invalid_arg
      (Printf.sprintf
         "Camavel_db.Jobs: max_attempts must be >= 1 for %S (got %d)" spec.name
         spec.max_attempts);
  if (not (Float.is_finite spec.lease_s)) || spec.lease_s <= 0.0 then
    invalid_arg
      (Printf.sprintf "Camavel_db.Jobs: lease_s must be > 0.0 for %S (got %f)"
         spec.name spec.lease_s);
  let seen = Hashtbl.create (List.length spec.upcasters) in
  List.iter
    (fun (v, _) ->
      if v < 1 || v >= spec.payload_version then
        invalid_arg
          (Printf.sprintf
             "Camavel_db.Jobs: upcaster version %d for %S must satisfy 1 <= v \
              < %d"
             v spec.name spec.payload_version);
      if Hashtbl.mem seen v then
        invalid_arg
          (Printf.sprintf
             "Camavel_db.Jobs: duplicate upcaster for version %d on job %S" v
             spec.name);
      Hashtbl.add seen v ())
    spec.upcasters

let make_spec ~name ?(queue = "default") ?(payload_version = 1)
    ?(upcasters = []) ?(max_attempts = 5) ?(lease_s = 30.0)
    ?(backoff = Exponential { base_s = 1.0; max_s = 60.0; jitter = true })
    ~contract ~encode_json ~decode_json ~handler () =
  let spec =
    {
      name;
      queue;
      payload_version;
      upcasters;
      contract;
      encode_json;
      decode_json;
      max_attempts;
      lease_s;
      backoff;
      handler;
    }
  in
  validate_spec spec;
  spec

let decode_payload (spec : 'a spec) ~stored_version ~payload_json =
  match Yojson.Safe.from_string payload_json with
  | exception Yojson.Json_error msg -> Error (Invalid_json msg)
  | raw_json -> (
      let _meta_opt, initial_json = Trace_context.unwrap_job_payload raw_json in
      if stored_version < 1 then
        Error
          (Missing_upcaster
             {
               from_version = stored_version;
               target_version = spec.payload_version;
             })
      else if stored_version > spec.payload_version then
        Error
          (Unsupported_future_version
             { stored = stored_version; current = spec.payload_version })
      else
        let rec upcast v json =
          if v = spec.payload_version then Ok json
          else
            match List.assoc_opt v spec.upcasters with
            | None ->
                Error
                  (Missing_upcaster
                     { from_version = v; target_version = spec.payload_version })
            | Some fn -> (
                match fn json with
                | Ok next_json -> upcast (v + 1) next_json
                | Error reason ->
                    Error (Upcaster_failed { from_version = v; reason })
                | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
                | exception exn ->
                    Error
                      (Upcaster_failed
                         { from_version = v; reason = Printexc.to_string exn }))
        in
        match upcast stored_version initial_json with
        | Error _ as err -> err
        | Ok upgraded_json -> (
            match spec.decode_json upgraded_json with
            | Ok decoded -> Ok decoded
            | Error msg -> Error (Decode_failed msg)
            | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
            | exception exn -> Error (Decode_failed (Printexc.to_string exn))))

let compute_backoff_s ?(rng = Random.float) backoff ~attempt =
  let eff_attempt = max 1 attempt in
  match backoff with
  | Fixed s -> if Float.is_finite s then Float.max 0.0 s else 0.0
  | Exponential { base_s; max_s; jitter } ->
      let base = if Float.is_finite base_s then Float.max 0.0 base_s else 0.0 in
      let cap = if Float.is_finite max_s then Float.max 0.0 max_s else 0.0 in
      let exp = min 30 (eff_attempt - 1) in
      let raw = base *. Float.pow 2.0 (float_of_int exp) in
      let exp_s = if Float.is_finite raw then Float.min cap raw else cap in
      if not jitter then exp_s
      else
        let half = 0.5 *. exp_s in
        let extra =
          if half <= 0.0 then 0.0
          else
            let drawn = rng half in
            if Float.is_finite drawn then Float.min half (Float.max 0.0 drawn)
            else 0.0
        in
        half +. extra

let backoff_seconds backoff ~attempts =
  compute_backoff_s backoff ~attempt:attempts

module Registry = struct
  type packed = Packed : 'a spec -> packed
  type t = (string, packed) Hashtbl.t

  let create () = Hashtbl.create 16

  let register tbl spec =
    validate_spec spec;
    Hashtbl.replace tbl spec.name (Packed spec)

  let has tbl name = Hashtbl.mem tbl name
  let lookup tbl name = Hashtbl.find_opt tbl name

  let names tbl =
    Hashtbl.to_seq_keys tbl |> List.of_seq |> List.sort String.compare
end

let deferral_key : float option ref Eio.Fiber.key = Eio.Fiber.create_key ()

let defer_current ~delay_s =
  match Eio.Fiber.get deferral_key with
  | None -> false
  | Some delay ->
      delay := Some delay_s;
      true

let with_deferral f =
  let delay = ref None in
  let result = Eio.Fiber.with_binding deferral_key delay f in
  (result, !delay)

let current_job_id_key : int64 Eio.Fiber.key = Eio.Fiber.create_key ()

let current_job_id () =
  try Eio.Fiber.get current_job_id_key with Stdlib.Effect.Unhandled _ -> None

let with_job_id job_id f = Eio.Fiber.with_binding current_job_id_key job_id f
let rfc3339_ms t = Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:3 t

let parse_sqlite_ts s =
  match Ptime.of_rfc3339 s with
  | Ok (t, _, _) -> t
  | Error _ -> (
      match Ptime.of_rfc3339 (s ^ "Z") with
      | Ok (t, _, _) -> t
      | Error _ -> Ptime.epoch)

let add_seconds t secs =
  let safe_secs = if Float.is_finite secs then Float.max 0.0 secs else 0.0 in
  match Ptime.Span.of_float_s safe_secs with
  | None -> t
  | Some span -> Option.value (Ptime.add_span t span) ~default:t

let insert_job_pg_req =
  Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_db.Jobs.insert_job_pg"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.(t6 string string int32 string int32 (option ptime))
      ->! Caqti_type.int64
      @@ "INSERT INTO jobs (queue, job_name, payload_version, payload, \
          max_attempts, available_at) VALUES (?, ?, ?, ?::jsonb, ?, \
          COALESCE(?, now())) RETURNING id")

let insert_job_sqlite_req =
  Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_db.Jobs.insert_job_sqlite"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.(t6 string string int32 string int32 (option string))
      ->! Caqti_type.int64
      @@ "INSERT INTO jobs (queue, job_name, payload_version, payload, \
          max_attempts, available_at) VALUES (?, ?, ?, ?, ?, COALESCE(?, \
          strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))) RETURNING id")

let pg_job_row_type =
  let open Caqti_type in
  t2
    (t6 int64 string string int32 string int32)
    (t5 int32 ptime (option ptime) (option string) ptime)

let sqlite_job_row_type =
  let open Caqti_type in
  t2
    (t6 int64 string string int32 string int32)
    (t5 int32 string (option string) (option string) string)

(* Only the earliest ready tick for each run may compete for a lease. Ticks are
   matched by run ID because the rest of the payload carries trace metadata,
   which differs between the requests that enqueued them.
   SKIP LOCKED must not advance to a second tick for the same run. *)
let claim_next_pg_req =
  Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_db.Jobs.claim_next_pg"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string float string) ->? pg_job_row_type)
      @@ "WITH candidate AS (SELECT id FROM jobs WHERE queue = \
          ANY(string_to_array(?, ',')) AND available_at <= now() AND attempts \
          < max_attempts AND (leased_until IS NULL OR leased_until <= now()) \
          AND (job_name <> 'camavel.workflow.tick' OR NOT EXISTS ( SELECT 1 \
          FROM jobs AS peer WHERE peer.job_name = jobs.job_name AND peer.queue \
          = jobs.queue AND peer.payload->>'runId' = jobs.payload->>'runId' AND \
          peer.id <> jobs.id AND (peer.leased_until > now() OR (peer.attempts \
          < peer.max_attempts AND (peer.available_at,peer.id) < \
          (jobs.available_at,jobs.id))))) ORDER BY available_at ASC, id ASC \
          FOR UPDATE SKIP LOCKED LIMIT 1) UPDATE jobs AS j SET attempts = \
          j.attempts + 1, leased_until = now() + (? * interval '1 second'), \
          leased_by = ? FROM candidate WHERE j.id = candidate.id RETURNING \
          j.id, j.queue, j.job_name, j.payload_version, j.payload::text, \
          j.attempts, j.max_attempts, j.available_at, j.leased_until, \
          j.leased_by, j.created_at")

let claim_next_sqlite_req =
  Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_db.Jobs.claim_next_sqlite"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.(t5 string string string string string)
      ->? sqlite_job_row_type
      @@ "UPDATE jobs SET attempts = attempts + 1, leased_until = ?, leased_by \
          = ? WHERE id = (SELECT id FROM jobs WHERE instr(',' || ? || ',', ',' \
          || queue || ',') > 0 AND available_at <= ? AND attempts < \
          max_attempts AND (leased_until IS NULL OR leased_until <= ?) AND \
          (job_name <> 'camavel.workflow.tick' OR NOT EXISTS ( SELECT 1 FROM \
          jobs AS peer WHERE peer.job_name = jobs.job_name AND peer.queue = \
          jobs.queue AND json_extract(peer.payload, '$.runId') = \
          json_extract(jobs.payload, '$.runId') AND peer.id <> jobs.id AND \
          (peer.leased_until > strftime('%Y-%m-%dT%H:%M:%fZ','now') OR \
          (peer.attempts < peer.max_attempts AND (peer.available_at,peer.id) < \
          (jobs.available_at,jobs.id))))) ORDER BY available_at ASC, id ASC \
          LIMIT 1) RETURNING id, queue, job_name, payload_version, payload, \
          attempts, max_attempts, available_at, leased_until, leased_by, \
          created_at")

let sweep_exhausted_pg_req =
  Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_db.Jobs.sweep_exhausted_pg"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->* Caqti_type.int64)
      @@ "WITH exhausted AS (SELECT id, queue, job_name, payload_version, \
          payload FROM jobs WHERE queue = ANY(string_to_array(?, ',')) AND \
          attempts >= max_attempts AND leased_until IS NOT NULL AND \
          leased_until <= now() FOR UPDATE SKIP LOCKED), ins AS (INSERT INTO \
          failed_jobs (original_job_id, queue, job_name, payload_version, \
          payload, last_error) SELECT id, queue, job_name, payload_version, \
          payload, ? FROM exhausted ON CONFLICT (original_job_id) DO NOTHING) \
          DELETE FROM jobs WHERE id IN (SELECT id FROM exhausted) RETURNING id")

let find_exhausted_sqlite_req =
  Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_db.Jobs.find_exhausted_sqlite"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string)
      ->* Caqti_type.(t5 int64 string string int32 string))
      @@ "SELECT id, queue, job_name, payload_version, payload FROM jobs WHERE \
          instr(',' || ? || ',', ',' || queue || ',') > 0 AND attempts >= \
          max_attempts AND leased_until IS NOT NULL AND leased_until <= ?")

let insert_failed_pg_req =
  Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_db.Jobs.insert_failed_pg"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.(t6 int64 string string int32 string string)
      ->. Caqti_type.unit
      @@ "INSERT INTO failed_jobs (original_job_id, queue, job_name, \
          payload_version, payload, last_error) VALUES (?, ?, ?, ?, ?::jsonb, \
          ?) ON CONFLICT (original_job_id) DO NOTHING")

let insert_failed_sqlite_req =
  Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_db.Jobs.insert_failed_sqlite"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.(t6 int64 string string int32 string string)
      ->. Caqti_type.unit
      @@ "INSERT INTO failed_jobs (original_job_id, queue, job_name, \
          payload_version, payload, last_error) VALUES (?, ?, ?, ?, ?, ?) ON \
          CONFLICT (original_job_id) DO NOTHING")

let delete_job_req =
  Query_registry.register ~dialects:`Both ~name:"Camavel_db.Jobs.delete_job"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.int64 ->. Caqti_type.unit) @@ "DELETE FROM jobs WHERE id = ?")

let renew_lease_pg_req =
  Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_db.Jobs.renew_lease_pg"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 float int64 string) ->? Caqti_type.int64)
      @@ "UPDATE jobs SET leased_until = now() + (? * interval '1 second') \
          WHERE id = ? AND leased_by = ? RETURNING id")

let renew_lease_sqlite_req =
  Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_db.Jobs.renew_lease_sqlite"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string int64 string) ->? Caqti_type.int64)
      @@ "UPDATE jobs SET leased_until = ? WHERE id = ? AND leased_by = ? \
          RETURNING id")

let complete_fenced_req =
  Query_registry.register ~dialects:`Both
    ~name:"Camavel_db.Jobs.complete_fenced"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 int64 string) ->? Caqti_type.int64)
      @@ "DELETE FROM jobs WHERE id = ? AND leased_by = ? RETURNING id")

let reschedule_retry_pg_req =
  Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_db.Jobs.reschedule_retry_pg"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 float int64 string) ->? Caqti_type.int64)
      @@ "UPDATE jobs SET available_at = now() + (? * interval '1 second'), \
          leased_until = NULL, leased_by = NULL WHERE id = ? AND leased_by = ? \
          RETURNING id")

let reschedule_retry_sqlite_req =
  Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_db.Jobs.reschedule_retry_sqlite"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string int64 string) ->? Caqti_type.int64)
      @@ "UPDATE jobs SET available_at = ?, leased_until = NULL, leased_by = \
          NULL WHERE id = ? AND leased_by = ? RETURNING id")

let defer_pg_req =
  Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_db.Jobs.defer_pg" ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 float int64 string) ->? Caqti_type.int64)
      @@ "UPDATE jobs SET attempts = attempts - 1, available_at = now() + (? * \
          interval '1 second'), leased_until = NULL, leased_by = NULL WHERE id \
          = ? AND leased_by = ? RETURNING id")

let defer_sqlite_req =
  Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_db.Jobs.defer_sqlite"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string int64 string) ->? Caqti_type.int64)
      @@ "UPDATE jobs SET attempts = attempts - 1, available_at = ?, \
          leased_until = NULL, leased_by = NULL WHERE id = ? AND leased_by = ? \
          RETURNING id")

let release_lease_pg_req =
  Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_db.Jobs.release_lease_pg"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 bool int64 string) ->? Caqti_type.int64)
      @@ "UPDATE jobs SET leased_until = NULL, leased_by = NULL, attempts = \
          CASE WHEN ? THEN GREATEST(0, attempts - 1) ELSE attempts END WHERE \
          id = ? AND leased_by = ? RETURNING id")

let release_lease_sqlite_req =
  Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_db.Jobs.release_lease_sqlite"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 int int64 string) ->? Caqti_type.int64)
      @@ "UPDATE jobs SET leased_until = NULL, leased_by = NULL, attempts = \
          CASE WHEN ? <> 0 THEN MAX(0, attempts - 1) ELSE attempts END WHERE \
          id = ? AND leased_by = ? RETURNING id")

let archive_delete_pg_req =
  Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_db.Jobs.archive_delete_pg"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 int64 string)
      ->? Caqti_type.(t5 int64 string string int32 string))
      @@ "DELETE FROM jobs WHERE id = ? AND leased_by = ? RETURNING id, queue, \
          job_name, payload_version, payload::text")

let archive_delete_sqlite_req =
  Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_db.Jobs.archive_delete_sqlite"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 int64 string)
      ->? Caqti_type.(t5 int64 string string int32 string))
      @@ "DELETE FROM jobs WHERE id = ? AND leased_by = ? RETURNING id, queue, \
          job_name, payload_version, payload")

let archive_upsert_failed_pg_req =
  Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_db.Jobs.archive_upsert_failed_pg"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.(t6 int64 string string int32 string string)
      ->! Caqti_type.int64
      @@ "INSERT INTO failed_jobs (original_job_id, queue, job_name, \
          payload_version, payload, last_error, failed_at) VALUES (?, ?, ?, ?, \
          ?::jsonb, ?, now()) ON CONFLICT (original_job_id) DO UPDATE SET \
          queue = EXCLUDED.queue, job_name = EXCLUDED.job_name, \
          payload_version = EXCLUDED.payload_version, payload = \
          EXCLUDED.payload, last_error = EXCLUDED.last_error, failed_at = \
          now() RETURNING id")

let archive_upsert_failed_sqlite_req =
  Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_db.Jobs.archive_upsert_failed_sqlite"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.(t7 int64 string string int32 string string string)
      ->! Caqti_type.int64
      @@ "INSERT INTO failed_jobs (original_job_id, queue, job_name, \
          payload_version, payload, last_error, failed_at) VALUES (?, ?, ?, ?, \
          ?, ?, ?) ON CONFLICT (original_job_id) DO UPDATE SET queue = \
          excluded.queue, job_name = excluded.job_name, payload_version = \
          excluded.payload_version, payload = excluded.payload, last_error = \
          excluded.last_error, failed_at = excluded.failed_at RETURNING id")

let reschedule_pg_req =
  Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_db.Jobs.reschedule_pg"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 ptime int64) ->. Caqti_type.unit)
      @@ "UPDATE jobs SET available_at = ?, leased_until = NULL, leased_by = \
          NULL WHERE id = ?")

let reschedule_sqlite_req =
  Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_db.Jobs.reschedule_sqlite"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string int64) ->. Caqti_type.unit)
      @@ "UPDATE jobs SET available_at = ?, leased_until = NULL, leased_by = \
          NULL WHERE id = ?")

let queue_lag_pg_req =
  Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_db.Jobs.queue_lag_pg"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->! Caqti_type.(t2 int64 float))
      @@ "SELECT COUNT(*)::bigint, COALESCE(EXTRACT(EPOCH FROM (now() - \
          MIN(available_at))), 0.0)::float8 FROM jobs WHERE (? = '' OR queue = \
          ?) AND available_at <= now() AND (leased_until IS NULL OR \
          leased_until <= now())")

let queue_lag_sqlite_req =
  Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_db.Jobs.queue_lag_sqlite"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->! Caqti_type.(t2 int64 (option string)))
      @@ "SELECT COUNT(*), MIN(available_at) FROM jobs WHERE (? = '' OR queue \
          = ?) AND available_at <= strftime('%Y-%m-%dT%H:%M:%fZ', 'now') AND \
          (leased_until IS NULL OR leased_until <= \
          strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))")

type enqueue_event = {
  job_id : int64;
  queue : string;
  job_name : string;
  payload_version : int;
  trace_context : Trace_context.t option;
}

type queue_lag = { ready_depth : int; oldest_lag_s : float }

let enqueue_hook : (enqueue_event -> unit) option Atomic.t = Atomic.make None
let set_enqueue_hook hook = Atomic.set enqueue_hook hook

let emit_enqueue ev =
  match Atomic.get enqueue_hook with
  | None -> ()
  | Some fn -> (
      try fn ev with Eio.Cancel.Cancelled _ as exn -> raise exn | _ -> ())

let enqueue ?available_at tx (spec : 'a spec) payload =
  validate_queue_name spec.queue;
  let trace_context = Trace_context.current () in
  let payload_json =
    spec.encode_json payload
    |> Trace_context.embed_in_job_payload trace_context
    |> Yojson.Safe.to_string
  in
  let raw_id =
    match Tx.dialect tx with
    | Dialect.Postgres ->
        Query.find ~name:"Camavel_db.Jobs.insert_job_pg" tx insert_job_pg_req
          ( spec.queue,
            spec.name,
            Int32.of_int spec.payload_version,
            payload_json,
            Int32.of_int spec.max_attempts,
            available_at )
    | Dialect.Sqlite ->
        Query.find ~name:"Camavel_db.Jobs.insert_job_sqlite" tx
          insert_job_sqlite_req
          ( spec.queue,
            spec.name,
            Int32.of_int spec.payload_version,
            payload_json,
            Int32.of_int spec.max_attempts,
            Option.map rfc3339_ms available_at )
  in
  Query.notify tx ~channel:"camavel_jobs" ~payload:spec.queue;
  emit_enqueue
    {
      job_id = raw_id;
      queue = spec.queue;
      job_name = spec.name;
      payload_version = spec.payload_version;
      trace_context;
    };
  raw_id

let record_of_pg_row
    ( (id, queue, job_name, payload_version, payload_json, attempts),
      (max_attempts, available_at, leased_until, leased_by, created_at) ) =
  {
    id;
    queue;
    job_name;
    payload_version = Int32.to_int payload_version;
    payload_json;
    attempts = Int32.to_int attempts;
    max_attempts = Int32.to_int max_attempts;
    available_at;
    leased_until;
    leased_by;
    created_at;
  }

let record_of_sqlite_row
    ( (id, queue, job_name, payload_version, payload_json, attempts),
      (max_attempts, available_at, leased_until, leased_by, created_at) ) =
  {
    id;
    queue;
    job_name;
    payload_version = Int32.to_int payload_version;
    payload_json;
    attempts = Int32.to_int attempts;
    max_attempts = Int32.to_int max_attempts;
    available_at = parse_sqlite_ts available_at;
    leased_until = Option.map parse_sqlite_ts leased_until;
    leased_by;
    created_at = parse_sqlite_ts created_at;
  }

let expired_lease_error = "Lease expired after max_attempts"

let sweep_exhausted_tx tx ~queues_csv ~now_s =
  match Tx.dialect tx with
  | Dialect.Postgres ->
      let ids =
        Query.collect_list ~name:"Camavel_db.Jobs.sweep_exhausted_pg" tx
          sweep_exhausted_pg_req
          (queues_csv, expired_lease_error)
      in
      List.length ids
  | Dialect.Sqlite ->
      let rows =
        Query.collect_list ~name:"Camavel_db.Jobs.find_exhausted_sqlite" tx
          find_exhausted_sqlite_req (queues_csv, now_s)
      in
      List.iter
        (fun (id, queue, job_name, payload_version, payload_json) ->
          Query.exec ~name:"Camavel_db.Jobs.insert_failed_sqlite" tx
            insert_failed_sqlite_req
            ( id,
              queue,
              job_name,
              payload_version,
              payload_json,
              expired_lease_error );
          Query.exec ~name:"Camavel_db.Jobs.delete_job" tx delete_job_req id)
        rows;
      List.length rows

let sweep_expired_exhausted pool ~queues =
  if queues = [] then 0
  else (
    List.iter validate_queue_name queues;
    let queues_csv = String.concat "," queues in
    let now_s = rfc3339_ms (Ptime_clock.now ()) in
    match
      Tx.transaction ~sqlite_mode:`Immediate pool (fun tx ->
          Ok (sweep_exhausted_tx tx ~queues_csv ~now_s))
    with
    | Ok n -> n
    | Error () -> 0)

let claim_next pool ~worker_id ~queues ~lease_s =
  if queues = [] then None
  else (
    List.iter validate_queue_name queues;
    let queues_csv = String.concat "," queues in
    let res =
      match Pool.dialect pool with
      | Dialect.Postgres ->
          Tx.transaction pool (fun tx ->
              ignore (sweep_exhausted_tx tx ~queues_csv ~now_s:"");
              let row =
                Query.find_opt ~name:"Camavel_db.Jobs.claim_next_pg" tx
                  claim_next_pg_req
                  (queues_csv, lease_s, worker_id)
              in
              Ok (Option.map record_of_pg_row row))
      | Dialect.Sqlite ->
          let now = Ptime_clock.now () in
          let now_s = rfc3339_ms now in
          let lease_s_iso = rfc3339_ms (add_seconds now lease_s) in
          Tx.transaction ~sqlite_mode:`Immediate pool (fun tx ->
              ignore (sweep_exhausted_tx tx ~queues_csv ~now_s);
              let row =
                Query.find_opt ~name:"Camavel_db.Jobs.claim_next_sqlite" tx
                  claim_next_sqlite_req
                  (lease_s_iso, worker_id, queues_csv, now_s, now_s)
              in
              Ok (Option.map record_of_sqlite_row row))
    in
    match res with Ok opt -> opt | Error () -> None)

let renew_lease pool ~job_id ~worker_id ~lease_s =
  let safe_lease =
    if Float.is_finite lease_s then Float.max 0.01 lease_s else 30.0
  in
  let found =
    match Pool.dialect pool with
    | Dialect.Postgres ->
        Query.On_pool.find_opt ~name:"Camavel_db.Jobs.renew_lease_pg" pool
          renew_lease_pg_req
          (safe_lease, job_id, worker_id)
    | Dialect.Sqlite ->
        let next_lease_iso =
          rfc3339_ms (add_seconds (Ptime_clock.now ()) safe_lease)
        in
        Query.On_pool.find_opt ~name:"Camavel_db.Jobs.renew_lease_sqlite" pool
          renew_lease_sqlite_req
          (next_lease_iso, job_id, worker_id)
  in
  Option.is_some found

let complete pool ~job_id ~worker_id =
  let found =
    Query.On_pool.find_opt ~name:"Camavel_db.Jobs.complete_fenced" pool
      complete_fenced_req (job_id, worker_id)
  in
  Option.is_some found

let reschedule_retry pool ~job_id ~worker_id ~delay_s =
  let safe_delay =
    if Float.is_finite delay_s then Float.max 0.0 delay_s else 0.0
  in
  let found =
    match Pool.dialect pool with
    | Dialect.Postgres ->
        Query.On_pool.find_opt ~name:"Camavel_db.Jobs.reschedule_retry_pg" pool
          reschedule_retry_pg_req
          (safe_delay, job_id, worker_id)
    | Dialect.Sqlite ->
        let next_avail_iso =
          rfc3339_ms (add_seconds (Ptime_clock.now ()) safe_delay)
        in
        Query.On_pool.find_opt ~name:"Camavel_db.Jobs.reschedule_retry_sqlite"
          pool reschedule_retry_sqlite_req
          (next_avail_iso, job_id, worker_id)
  in
  Option.is_some found

let defer pool ~job_id ~worker_id ~delay_s =
  let safe_delay =
    if Float.is_finite delay_s then Float.max 0.0 delay_s else 0.0
  in
  let found =
    match Pool.dialect pool with
    | Dialect.Postgres ->
        Query.On_pool.find_opt ~name:"Camavel_db.Jobs.defer_pg" pool
          defer_pg_req
          (safe_delay, job_id, worker_id)
    | Dialect.Sqlite ->
        let next_avail_iso =
          rfc3339_ms (add_seconds (Ptime_clock.now ()) safe_delay)
        in
        Query.On_pool.find_opt ~name:"Camavel_db.Jobs.defer_sqlite" pool
          defer_sqlite_req
          (next_avail_iso, job_id, worker_id)
  in
  Option.is_some found

let release_lease pool ~job_id ~worker_id ~decrement_attempt =
  let found =
    match Pool.dialect pool with
    | Dialect.Postgres ->
        Query.On_pool.find_opt ~name:"Camavel_db.Jobs.release_lease_pg" pool
          release_lease_pg_req
          (decrement_attempt, job_id, worker_id)
    | Dialect.Sqlite ->
        let dec_int = if decrement_attempt then 1 else 0 in
        Query.On_pool.find_opt ~name:"Camavel_db.Jobs.release_lease_sqlite" pool
          release_lease_sqlite_req
          (dec_int, job_id, worker_id)
  in
  Option.is_some found

let archive_failed pool ~job_id ~worker_id ~last_error =
  let res =
    Tx.transaction ~sqlite_mode:`Immediate pool (fun tx ->
        let deleted =
          match Tx.dialect tx with
          | Dialect.Postgres ->
              Query.find_opt ~name:"Camavel_db.Jobs.archive_delete_pg" tx
                archive_delete_pg_req (job_id, worker_id)
          | Dialect.Sqlite ->
              Query.find_opt ~name:"Camavel_db.Jobs.archive_delete_sqlite" tx
                archive_delete_sqlite_req (job_id, worker_id)
        in
        match deleted with
        | None -> Ok None
        | Some (orig_id, queue, job_name, payload_version, payload_json) ->
            let failed_id =
              match Tx.dialect tx with
              | Dialect.Postgres ->
                  Query.find ~name:"Camavel_db.Jobs.archive_upsert_failed_pg" tx
                    archive_upsert_failed_pg_req
                    ( orig_id,
                      queue,
                      job_name,
                      payload_version,
                      payload_json,
                      last_error )
              | Dialect.Sqlite ->
                  let failed_at = rfc3339_ms (Ptime_clock.now ()) in
                  Query.find
                    ~name:"Camavel_db.Jobs.archive_upsert_failed_sqlite" tx
                    archive_upsert_failed_sqlite_req
                    ( orig_id,
                      queue,
                      job_name,
                      payload_version,
                      payload_json,
                      last_error,
                      failed_at )
            in
            Ok (Some failed_id))
  in
  match res with Ok opt -> opt | Error () -> None

let fail_or_retry pool ~(record : job_record) ~backoff ~error_msg =
  match record.leased_by with
  | None -> `Lease_lost
  | Some worker_id ->
      if record.attempts >= record.max_attempts then
        match
          archive_failed pool ~job_id:record.id ~worker_id ~last_error:error_msg
        with
        | Some _ -> `Dead_lettered
        | None -> `Lease_lost
      else
        let delay_s = compute_backoff_s backoff ~attempt:record.attempts in
        let next_at = add_seconds (Ptime_clock.now ()) delay_s in
        if reschedule_retry pool ~job_id:record.id ~worker_id ~delay_s then
          `Retried next_at
        else `Lease_lost

let run_job pool (spec : 'a spec) (record : job_record) =
  match
    decode_payload spec ~stored_version:record.payload_version
      ~payload_json:record.payload_json
  with
  | Error err -> Error (decode_failure_to_string err)
  | Ok payload -> with_job_id record.id (fun () -> spec.handler pool payload)

let run_record pool (registry : Registry.t) (record : job_record) =
  match Registry.lookup registry record.job_name with
  | None ->
      let err = "Unregistered job handler: " ^ record.job_name in
      ignore (fail_or_retry pool ~record ~backoff:(Fixed 0.0) ~error_msg:err);
      Error err
  | Some (Registry.Packed spec) -> (
      match with_deferral (fun () -> run_job pool spec record) with
      | Ok (), Some delay_s ->
          let worker_id = Option.get record.leased_by in
          if defer pool ~job_id:record.id ~worker_id ~delay_s then Ok ()
          else Error "Job lease lost during deferral"
      | Ok (), None ->
          let wid = Option.value record.leased_by ~default:"" in
          ignore (complete pool ~job_id:record.id ~worker_id:wid);
          Ok ()
      | Error err, _ ->
          ignore
            (fail_or_retry pool ~record ~backoff:spec.backoff ~error_msg:err);
          Error err)

let queue_lag_stats ?(timeout_s = 1.0) ?queue pool =
  let queue_filter =
    match queue with
    | None -> Ok ""
    | Some q -> (
        try
          validate_queue_name q;
          Ok q
        with Invalid_argument msg -> Error msg)
  in
  match queue_filter with
  | Error msg -> Error msg
  | Ok q -> (
      match
        Pool.Internal.with_timeout_slot ~timeout_s pool (fun conn poisoned ->
            let (module C : Caqti_eio.CONNECTION) = conn in
            match Pool.dialect pool with
            | Dialect.Postgres -> (
                match C.find queue_lag_pg_req (q, q) with
                | Ok (cnt, lag_s) ->
                    let ready_depth = max 0 (Int64.to_int cnt) in
                    let oldest_lag_s =
                      if Float.is_finite lag_s then Float.max 0.0 lag_s else 0.0
                    in
                    Ok { ready_depth; oldest_lag_s }
                | Error err ->
                    poisoned := true;
                    Error (Caqti_error.show err))
            | Dialect.Sqlite -> (
                match C.find queue_lag_sqlite_req (q, q) with
                | Ok (cnt, oldest_opt) ->
                    let ready_depth = max 0 (Int64.to_int cnt) in
                    let oldest_lag_s =
                      match oldest_opt with
                      | None -> 0.0
                      | Some ts_str ->
                          let oldest = parse_sqlite_ts ts_str in
                          let diff_s =
                            Ptime.diff (Ptime_clock.now ()) oldest
                            |> Ptime.Span.to_float_s
                          in
                          if Float.is_finite diff_s then Float.max 0.0 diff_s
                          else 0.0
                    in
                    Ok { ready_depth; oldest_lag_s }
                | Error err ->
                    poisoned := true;
                    Error (Caqti_error.show err)))
      with
      | Ok (Ok lag) -> Ok lag
      | Ok (Error msg) -> Error msg
      | Error msg -> Error msg)

let ensure_registered () =
  ignore
    ( insert_job_pg_req,
      insert_job_sqlite_req,
      claim_next_pg_req,
      claim_next_sqlite_req,
      sweep_exhausted_pg_req,
      find_exhausted_sqlite_req,
      insert_failed_pg_req,
      insert_failed_sqlite_req,
      delete_job_req,
      renew_lease_pg_req,
      renew_lease_sqlite_req,
      complete_fenced_req,
      defer_pg_req,
      defer_sqlite_req,
      reschedule_retry_pg_req,
      reschedule_retry_sqlite_req,
      release_lease_pg_req,
      release_lease_sqlite_req,
      archive_delete_pg_req,
      archive_delete_sqlite_req,
      archive_upsert_failed_pg_req,
      archive_upsert_failed_sqlite_req,
      reschedule_pg_req,
      reschedule_sqlite_req,
      queue_lag_pg_req,
      queue_lag_sqlite_req )
