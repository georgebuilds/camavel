(* MIT License. Strictly opt-in operator incident drill middleware enabled
   solely when [CAMAVEL_ENABLE_CHAOS_PROBES=true]. *)

module Http_lib = Camavel_http
module Route = Camavel_shared.Route

let simulated_db_outage = Atomic.make false

let is_enabled getenv =
  match getenv "CAMAVEL_ENABLE_CHAOS_PROBES" with
  | None -> false
  | Some raw -> (
      match String.lowercase_ascii (String.trim raw) with
      | "true" | "1" -> true
      | _ -> false)

let set_simulated_db_outage active = Atomic.set simulated_db_outage active

let probe_teams_pg_req =
  Caqti_request.Infix.(
    (Caqti_type.unit ->? Caqti_type.(t3 string string string))
    @@ "SELECT id::text, slug, name FROM support_teams ORDER BY slug ASC LIMIT \
        1")

let probe_teams_sqlite_req =
  Caqti_request.Infix.(
    (Caqti_type.unit ->? Caqti_type.(t3 string string string))
    @@ "SELECT id, slug, name FROM support_teams ORDER BY slug ASC LIMIT 1")

let[@inline never] raise_drill_failure summary =
  let res = raise (Failure summary) in
  Sys.opaque_identity res

let[@inline never] handle_unhandled_exn ~(env : Camavel.Env.t)
    ~raw_canary_summary =
  ignore
    (Camavel_db.Tx.transaction env.db (fun tx ->
         let req =
           match Camavel_db.Tx.dialect tx with
           | Camavel_db.Dialect.Postgres -> probe_teams_pg_req
           | Camavel_db.Dialect.Sqlite -> probe_teams_sqlite_req
         in
         ignore
           (Camavel_db.Query.find_opt ~name:"drill.probe_support_teams" tx req
              ());
         Ok ()));
  let res = raise_drill_failure raw_canary_summary in
  Sys.opaque_identity res

let parse_active_param req =
  match Http_lib.Request.query_param req "active" with
  | Some raw -> (
      match String.lowercase_ascii (String.trim raw) with
      | "true" | "1" -> true
      | "false" | "0" -> false
      | _ -> not (Atomic.get simulated_db_outage))
  | None -> not (Atomic.get simulated_db_outage)

let db_unhealthy_response req =
  Camavel.Telemetry.Log.warn ~component:"health.readyz"
    ~event:"health.readyz.db_unhealthy"
    ~fields:[ ("reason", `String "simulated_db_outage") ]
    "Database readiness probe failed";
  let payload =
    `Assoc
      [
        ("schemaVersion", `Int 1);
        ("status", `String "db_unhealthy");
        ("draining", `Bool false);
        ( "checks",
          `Assoc
            [
              ("shutdown", `String "running"); ("database", `String "unhealthy");
            ] );
      ]
  in
  let encoded = Yojson.Safe.to_string payload in
  let base_headers =
    [
      ("Content-Type", "application/json; charset=utf-8");
      ("Cache-Control", "no-store, no-cache, must-revalidate");
    ]
  in
  match Http_lib.Request.meth req with
  | Route.Method.HEAD ->
      let headers =
        Http_lib.Headers.of_list
          (base_headers
          @ [ ("Content-Length", string_of_int (String.length encoded)) ])
      in
      Http_lib.Response.empty ~headers Http_lib.Status.service_unavailable
  | _ ->
      let headers = Http_lib.Headers.of_list base_headers in
      Http_lib.Response.make ~headers Http_lib.Status.service_unavailable
        (Http_lib.Body.String encoded)

let middleware ~enabled ~(env : Camavel.Env.t) ~raw_canary_summary next =
  if not enabled then next
  else fun req ->
    match (Http_lib.Request.meth req, Http_lib.Request.path req) with
    | Route.Method.POST, "/_drill/unhandled-exn" ->
        handle_unhandled_exn ~env ~raw_canary_summary
    | Route.Method.POST, "/_drill/db-outage" ->
        let active = parse_active_param req in
        set_simulated_db_outage active;
        Http_lib.Response.json Http_lib.Status.ok
          (`Assoc
             [ ("schemaVersion", `Int 1); ("dbOutageActive", `Bool active) ])
        |> Http_lib.Response.with_header "Cache-Control" "no-store, private"
    | (Route.Method.GET | Route.Method.HEAD), "/readyz"
      when Atomic.get simulated_db_outage ->
        db_unhealthy_response req
    | _ -> next req
