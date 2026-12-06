type backoff =
  | Fixed of float
  | Exponential of { base_s : float; max_s : float; jitter : bool }

type 'a spec = {
  name : string;
  queue : string;
  payload_version : int;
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

module Registry = struct
  type packed = Packed : 'a spec -> packed
  type t = (string, packed) Hashtbl.t

  let create () = Hashtbl.create 16
  let register tbl spec = Hashtbl.replace tbl spec.name (Packed spec)
  let has tbl name = Hashtbl.mem tbl name
end

let current_job_id_key : int64 Eio.Fiber.key = Eio.Fiber.create_key ()

let current_job_id () =
  try Eio.Fiber.get current_job_id_key with Stdlib.Effect.Unhandled _ -> None

let with_job_id job_id f = Eio.Fiber.with_binding current_job_id_key job_id f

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

let backoff_seconds backoff ~attempts =
  let eff_attempts = max 1 attempts in
  match backoff with
  | Fixed s -> max 0.0 s
  | Exponential { base_s; max_s; jitter } ->
      let exp = min 30 (eff_attempts - 1) in
      let raw = min max_s (base_s *. Float.pow 2.0 (float_of_int exp)) in
      if not jitter then max 0.0 raw
      else
        let factor = 0.5 +. Random.float 0.5 in
        max 0.0 (raw *. factor)

let rfc3339_ms t = Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:3 t

let parse_sqlite_ts s =
  match Ptime.of_rfc3339 s with
  | Ok (t, _, _) -> t
  | Error _ -> (
      match Ptime.of_rfc3339 (s ^ "Z") with
      | Ok (t, _, _) -> t
      | Error _ -> Ptime.epoch)

let add_seconds t secs =
  match Ptime.Span.of_float_s (max 0.0 secs) with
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

let claim_next_pg_req =
  Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_db.Jobs.claim_next_pg"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.(t3 string float string) ->? pg_job_row_type)
      @@ "WITH candidate AS (SELECT id FROM jobs WHERE queue = \
          ANY(string_to_array(?, ',')) AND available_at <= now() AND attempts \
          < max_attempts AND (leased_until IS NULL OR leased_until <= now()) \
          ORDER BY available_at ASC, id ASC FOR UPDATE SKIP LOCKED LIMIT 1) \
          UPDATE jobs AS j SET attempts = j.attempts + 1, leased_until = now() \
          + (? * interval '1 second'), leased_by = ? FROM candidate WHERE j.id \
          = candidate.id RETURNING j.id, j.queue, j.job_name, \
          j.payload_version, j.payload::text, j.attempts, j.max_attempts, \
          j.available_at, j.leased_until, j.leased_by, j.created_at")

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
          max_attempts AND (leased_until IS NULL OR leased_until <= ?) ORDER \
          BY available_at ASC, id ASC LIMIT 1) RETURNING id, queue, job_name, \
          payload_version, payload, attempts, max_attempts, available_at, \
          leased_until, leased_by, created_at")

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
      @@ "INSERT OR IGNORE INTO failed_jobs (original_job_id, queue, job_name, \
          payload_version, payload, last_error) VALUES (?, ?, ?, ?, ?, ?)")

let delete_job_req =
  Query_registry.register ~dialects:`Both ~name:"Camavel_db.Jobs.delete_job"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      (Caqti_type.int64 ->. Caqti_type.unit) @@ "DELETE FROM jobs WHERE id = ?")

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

let enqueue ?available_at tx (spec : 'a spec) payload =
  validate_queue_name spec.queue;
  let payload_json = spec.encode_json payload |> Yojson.Safe.to_string in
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

let complete pool ~job_id =
  Query.On_pool.exec ~name:"Camavel_db.Jobs.delete_job" pool delete_job_req
    job_id

let fail_or_retry pool ~(record : job_record) ~backoff ~error_msg =
  if record.attempts >= record.max_attempts then (
    ignore
      (Tx.transaction ~sqlite_mode:`Immediate pool (fun tx ->
           (match Tx.dialect tx with
           | Dialect.Postgres ->
               Query.exec ~name:"Camavel_db.Jobs.insert_failed_pg" tx
                 insert_failed_pg_req
                 ( record.id,
                   record.queue,
                   record.job_name,
                   Int32.of_int record.payload_version,
                   record.payload_json,
                   error_msg )
           | Dialect.Sqlite ->
               Query.exec ~name:"Camavel_db.Jobs.insert_failed_sqlite" tx
                 insert_failed_sqlite_req
                 ( record.id,
                   record.queue,
                   record.job_name,
                   Int32.of_int record.payload_version,
                   record.payload_json,
                   error_msg ));
           Query.exec ~name:"Camavel_db.Jobs.delete_job" tx delete_job_req
             record.id;
           Ok ()));
    `Dead_lettered)
  else
    let delay_s = backoff_seconds backoff ~attempts:record.attempts in
    let next_at = add_seconds (Ptime_clock.now ()) delay_s in
    (match Pool.dialect pool with
    | Dialect.Postgres ->
        Query.On_pool.exec ~name:"Camavel_db.Jobs.reschedule_pg" pool
          reschedule_pg_req (next_at, record.id)
    | Dialect.Sqlite ->
        Query.On_pool.exec ~name:"Camavel_db.Jobs.reschedule_sqlite" pool
          reschedule_sqlite_req
          (rfc3339_ms next_at, record.id));
    `Retried next_at

let run_job pool (spec : 'a spec) (record : job_record) =
  match Yojson.Safe.from_string record.payload_json with
  | exception Yojson.Json_error msg -> Error ("Invalid job payload JSON: " ^ msg)
  | json -> (
      match spec.decode_json json with
      | Error msg -> Error ("Failed to decode job payload: " ^ msg)
      | Ok payload ->
          with_job_id record.id (fun () -> spec.handler pool payload))

let run_record pool (registry : Registry.t) (record : job_record) =
  match Hashtbl.find_opt registry record.job_name with
  | None ->
      let err = "Unregistered job handler: " ^ record.job_name in
      ignore (fail_or_retry pool ~record ~backoff:(Fixed 0.0) ~error_msg:err);
      Error err
  | Some (Registry.Packed spec) -> (
      match run_job pool spec record with
      | Ok () ->
          complete pool ~job_id:record.id;
          Ok ()
      | Error err ->
          ignore
            (fail_or_retry pool ~record ~backoff:spec.backoff ~error_msg:err);
          Error err)
