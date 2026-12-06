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
          ANY(string_to_array(?, ',')) AND available_at <= now() AND \
          (leased_until IS NULL OR leased_until <= now()) ORDER BY \
          available_at ASC, id ASC FOR UPDATE SKIP LOCKED LIMIT 1) UPDATE jobs \
          AS j SET attempts = j.attempts + 1, leased_until = now() + (? * \
          interval '1 second'), leased_by = ? FROM candidate WHERE j.id = \
          candidate.id RETURNING j.id, j.queue, j.job_name, j.payload_version, \
          j.payload::text, j.attempts, j.max_attempts, j.available_at, \
          j.leased_until, j.leased_by, j.created_at")

let claim_next_sqlite_req =
  Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_db.Jobs.claim_next_sqlite"
    ~module_path:"packages/camavel_db/jobs.ml"
    Caqti_request.Infix.(
      Caqti_type.(t5 string string string string string)
      ->? sqlite_job_row_type
      @@ "UPDATE jobs SET attempts = attempts + 1, leased_until = ?, leased_by \
          = ? WHERE id = (SELECT id FROM jobs WHERE instr(',' || ? || ',', ',' \
          || queue || ',') > 0 AND available_at <= ? AND (leased_until IS NULL \
          OR leased_until <= ?) ORDER BY available_at ASC, id ASC LIMIT 1) \
          RETURNING id, queue, job_name, payload_version, payload, attempts, \
          max_attempts, available_at, leased_until, leased_by, created_at")

let enqueue ?available_at tx spec payload =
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

let claim_next pool ~worker_id ~queues ~lease_s =
  if queues = [] then None
  else
    let queues_csv = String.concat "," queues in
    let res =
      match Pool.dialect pool with
      | Dialect.Postgres ->
          Tx.transaction pool (fun tx ->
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
              let row =
                Query.find_opt ~name:"Camavel_db.Jobs.claim_next_sqlite" tx
                  claim_next_sqlite_req
                  (lease_s_iso, worker_id, queues_csv, now_s, now_s)
              in
              Ok (Option.map record_of_sqlite_row row))
    in
    match res with Ok opt -> opt | Error () -> None
