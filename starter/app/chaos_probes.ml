(* MIT License. Strictly opt-in chaos verification fixtures enabled solely when
   [CAMAVEL_ENABLE_CHAOS_PROBES=true]. *)

module Http_lib = Camavel_http
module Route = Camavel_shared.Route

let job_name = "camavel.chaos_lease_probe"
let chaos_author_id = "00000000-0000-7000-8000-00000000c4a0"
let chaos_author_email = "chaos-probe@camavel.local"

let is_enabled getenv =
  match getenv "CAMAVEL_ENABLE_CHAOS_PROBES" with
  | None -> false
  | Some raw -> (
      match String.lowercase_ascii (String.trim raw) with
      | "true" | "1" -> true
      | _ -> false)

type probe_payload = {
  probe_id : string;
  post_id : string;
  first_attempt_hold_ms : int;
}

let count_of_int n =
  match Camavel_shared.Ids.Int32_count.of_int (max 0 n) with
  | Ok c -> c
  | Error msg -> failwith msg

let contract =
  Camavel_shared.Contract.object_ ~name:"ChaosLeaseProbePayload"
    (Camavel_shared.Contract.Obj.make
       (fun probe_id post_id first_attempt_hold_cnt ->
         {
           probe_id;
           post_id;
           first_attempt_hold_ms =
             Int32.to_int
               (Camavel_shared.Ids.Int32_count.to_int32 first_attempt_hold_cnt);
         })
    |> Camavel_shared.Contract.Obj.field "probeId"
         Camavel_shared.Contract.string (fun (p : probe_payload) -> p.probe_id)
    |> Camavel_shared.Contract.Obj.field "postId" Camavel_shared.Contract.string
         (fun (p : probe_payload) -> p.post_id)
    |> Camavel_shared.Contract.Obj.field "firstAttemptHoldMs"
         Camavel_shared.Contract.int32_count (fun (p : probe_payload) ->
           count_of_int p.first_attempt_hold_ms))

let encode_payload (p : probe_payload) : Yojson.Safe.t =
  `Assoc
    [
      ("probeId", `String p.probe_id);
      ("postId", `String p.post_id);
      ("firstAttemptHoldMs", `Int p.first_attempt_hold_ms);
    ]

let decode_payload (json : Yojson.Safe.t) : (probe_payload, string) result =
  let open Yojson.Safe.Util in
  try
    let probe_id = member "probeId" json |> to_string in
    let post_id = member "postId" json |> to_string in
    let first_attempt_hold_ms =
      match member "firstAttemptHoldMs" json with
      | `Int n -> max 0 (min 30000 n)
      | `Null -> 0
      | _ -> 0
    in
    Ok { probe_id; post_id; first_attempt_hold_ms }
  with exn ->
    Error ("invalid chaos_lease_probe payload: " ^ Printexc.to_string exn)

let fetch_job_attempts (pool : Camavel_db.Pool.t) (job_id : int64) : int option
    =
  let req =
    Caqti_request.Infix.(
      (Caqti_type.int64 ->? Caqti_type.int)
      @@ "SELECT attempts FROM jobs WHERE id = ?")
  in
  Camavel_db.Query.On_pool.find_opt ~name:"chaos.fetch_job_attempts" pool req
    job_id

let publish_post_idempotently (tx : Camavel_db.Tx.t) ~post_id =
  let sql =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres ->
        "UPDATE posts SET status = 'published', version = version + 1, \
         published_at = COALESCE(published_at, now()), updated_at = now() \
         WHERE id = ?::uuid AND status = 'draft'"
    | Camavel_db.Dialect.Sqlite ->
        "UPDATE posts SET status = 'published', version = version + 1, \
         published_at = COALESCE(published_at, strftime('%Y-%m-%dT%H:%M:%fZ', \
         'now')), updated_at = strftime('%Y-%m-%dT%H:%M:%fZ', 'now') WHERE id \
         = ? AND status = 'draft'"
  in
  let req =
    Caqti_request.Infix.((Caqti_type.string ->. Caqti_type.unit) @@ sql)
  in
  Camavel_db.Query.exec ~name:"chaos.publish_post_idempotent" tx req post_id

let make_job_spec (env : Camavel.Env.t) : probe_payload Camavel_db.Jobs.spec =
  Camavel_db.Jobs.make_spec ~name:job_name ~queue:"chaos" ~payload_version:1
    ~max_attempts:5 ~lease_s:4.0 ~contract ~encode_json:encode_payload
    ~decode_json:decode_payload
    ~handler:(fun pool payload ->
      let attempts =
        match Camavel_db.Jobs.current_job_id () with
        | Some jid -> Option.value (fetch_job_attempts pool jid) ~default:1
        | None -> 1
      in
      if attempts = 1 && payload.first_attempt_hold_ms > 0 then
        Eio.Time.sleep env.clock
          (float_of_int payload.first_attempt_hold_ms /. 1000.0);
      Camavel_db.Tx.transaction pool (fun tx ->
          publish_post_idempotently tx ~post_id:payload.post_id;
          Ok ()))
    ()

let register_jobs ~env registry =
  if is_enabled Sys.getenv_opt then
    Camavel_db.Jobs.Registry.register registry (make_job_spec env)

let ensure_chaos_author (tx : Camavel_db.Tx.t) =
  let sql =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres ->
        "INSERT INTO users (id, email, password_hash, email_verified_at) \
         VALUES (?::uuid, ?, 'chaos-probe-disabled-login', now()) ON CONFLICT \
         (id) DO NOTHING"
    | Camavel_db.Dialect.Sqlite ->
        "INSERT OR IGNORE INTO users (id, email, password_hash, \
         email_verified_at) VALUES (?, ?, 'chaos-probe-disabled-login', \
         strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))"
  in
  let req =
    Caqti_request.Infix.(
      (Caqti_type.(t2 string string) ->. Caqti_type.unit) @@ sql)
  in
  Camavel_db.Query.exec ~name:"chaos.ensure_author" tx req
    (chaos_author_id, chaos_author_email)

let insert_draft_post (tx : Camavel_db.Tx.t) ~post_id ~probe_id =
  let sql =
    match Camavel_db.Tx.dialect tx with
    | Camavel_db.Dialect.Postgres ->
        "INSERT INTO posts (id, team_slug, author_id, slug, title, body, \
         status, version) VALUES (?::uuid, 'acme', ?::uuid, ?, ?, 'Chaos lease \
         probe body', 'draft', 1)"
    | Camavel_db.Dialect.Sqlite ->
        "INSERT INTO posts (id, team_slug, author_id, slug, title, body, \
         status, version) VALUES (?, 'acme', ?, ?, ?, 'Chaos lease probe \
         body', 'draft', 1)"
  in
  let req =
    Caqti_request.Infix.(
      (Caqti_type.(t4 string string string string) ->. Caqti_type.unit) @@ sql)
  in
  let slug = "chaos-" ^ probe_id in
  let title = "Chaos Probe " ^ probe_id in
  Camavel_db.Query.exec ~name:"chaos.insert_draft_post" tx req
    (post_id, chaos_author_id, slug, title)

let handle_enqueue_lease_probe (env : Camavel.Env.t) (req : Http_lib.Request.t)
    =
  let body_str =
    match Http_lib.Request.read_body ~max_bytes:16384 req with
    | Ok s -> String.trim s
    | Error _ -> ""
  in
  let body_json =
    if String.length body_str = 0 then `Assoc []
    else
      try Yojson.Safe.from_string body_str
      with Yojson.Json_error _ -> `Assoc []
  in
  let open Yojson.Safe.Util in
  let probe_id =
    match member "probeId" body_json with
    | `String s when String.length (String.trim s) > 0 -> String.trim s
    | _ -> Camavel.Uuid_v7.generate_string ~clock:env.clock ()
  in
  let post_id =
    match member "postId" body_json with
    | `String s when String.length (String.trim s) > 0 -> String.trim s
    | _ -> Camavel.Uuid_v7.generate_string ~clock:env.clock ()
  in
  let first_attempt_hold_ms =
    match member "firstAttemptHoldMs" body_json with
    | `Int n -> max 0 (min 30000 n)
    | _ -> 10000
  in
  let spec = make_job_spec env in
  let payload = { probe_id; post_id; first_attempt_hold_ms } in
  match
    Camavel_db.Tx.transaction env.db (fun tx ->
        ensure_chaos_author tx;
        insert_draft_post tx ~post_id ~probe_id;
        let job_id = Camavel_db.Jobs.enqueue tx spec payload in
        Ok job_id)
  with
  | Ok job_id ->
      Http_lib.Response.json Http_lib.Status.created
        (`Assoc
           [
             ("schemaVersion", `Int 1);
             ("jobId", `String (Int64.to_string job_id));
             ("postId", `String post_id);
             ("probeId", `String probe_id);
           ])
      |> Http_lib.Response.with_header "Cache-Control" "no-store, private"
  | Error () ->
      Http_lib.Response.json Http_lib.Status.internal_server_error
        (`Assoc [ ("error", `String "enqueue_failed") ])

let handle_pg_sleep (env : Camavel.Env.t) (req : Http_lib.Request.t) =
  let ms =
    match Http_lib.Request.query_param req "ms" with
    | Some raw -> (
        match int_of_string_opt (String.trim raw) with
        | Some n -> max 50 (min 10000 n)
        | None -> 3000)
    | None -> 3000
  in
  let secs = float_of_int ms /. 1000.0 in
  ignore
    (Camavel_db.Tx.transaction env.db (fun tx ->
         match Camavel_db.Tx.dialect tx with
         | Camavel_db.Dialect.Postgres ->
             let req_sql =
               Caqti_request.Infix.(
                 (Caqti_type.float ->. Caqti_type.unit) @@ "SELECT pg_sleep(?)")
             in
             Camavel_db.Query.exec ~name:"chaos.pg_sleep" tx req_sql secs;
             Ok ()
         | Camavel_db.Dialect.Sqlite ->
             Eio.Time.sleep env.clock secs;
             Ok ()));
  Http_lib.Response.json Http_lib.Status.ok
    (`Assoc [ ("schemaVersion", `Int 1); ("sleptMs", `Int ms) ])
  |> Http_lib.Response.with_header "Cache-Control" "no-store, private"

let maybe_handle_http ~enabled ~env req =
  if not enabled then None
  else
    match (Http_lib.Request.meth req, Http_lib.Request.path req) with
    | Route.Method.POST, "/_chaos/enqueue-lease-probe" ->
        Some (handle_enqueue_lease_probe env req)
    | Route.Method.GET, "/_chaos/pg-sleep" -> Some (handle_pg_sleep env req)
    | _ -> None
