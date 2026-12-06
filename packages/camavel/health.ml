type readiness_status =
  | Ready of { db_latency_ms : float }
  | Draining
  | Db_unhealthy of { scrubbed_reason : string }

type config = {
  service_name : string;
  version : string;
  readyz_timeout_s : float;
  metrics_bearer_token : Secret.t option;
}

let default_config ?(service_name = "camavel") ?(version = Version.current)
    ?(readyz_timeout_s = 1.0) ?metrics_bearer_token () =
  { service_name; version; readyz_timeout_s; metrics_bearer_token }

let is_shutdown_or_pool_draining ~pool ~shutdown =
  Option.fold ~none:false ~some:Shutdown.is_draining shutdown
  || Camavel_db.Pool.is_draining pool

let check_readiness ~pool ?shutdown ~redactor ~timeout_s () =
  if is_shutdown_or_pool_draining ~pool ~shutdown then Draining
  else
    match Camavel_db.Pool.ping ~timeout_s pool with
    | Error raw ->
        if is_shutdown_or_pool_draining ~pool ~shutdown then Draining
        else
          Db_unhealthy
            { scrubbed_reason = Telemetry.Redactor.scrub_string redactor raw }
    | Ok db_latency_ms ->
        if is_shutdown_or_pool_draining ~pool ~shutdown then Draining
        else Ready { db_latency_ms }

let probe_cache_control = "no-store, no-cache, must-revalidate"

let json_for_get_or_head ~status ?extra_headers req json =
  let encoded = Yojson.Safe.to_string json in
  let base_headers =
    [
      ("Content-Type", "application/json; charset=utf-8");
      ("Cache-Control", probe_cache_control);
    ]
    @ Option.value extra_headers ~default:[]
  in
  match Camavel_http.Request.meth req with
  | Camavel_shared.Route.Method.HEAD ->
      let headers =
        Camavel_http.Headers.of_list
          (base_headers
          @ [ ("Content-Length", string_of_int (String.length encoded)) ])
      in
      Camavel_http.Response.empty ~headers status
  | _ ->
      let headers = Camavel_http.Headers.of_list base_headers in
      Camavel_http.Response.make ~headers status
        (Camavel_http.Body.String encoded)

let healthz_response ~telemetry ~(config : config) req =
  let payload =
    `Assoc
      [
        ("schemaVersion", `Int 1);
        ("status", `String "ok");
        ("service", `String config.service_name);
        ("version", `String config.version);
        ("uptimeSeconds", `Float (Telemetry.uptime_seconds telemetry));
      ]
  in
  json_for_get_or_head ~status:Camavel_http.Status.ok req payload

let readyz_response ~pool ?shutdown ~telemetry ~(config : config) req =
  match
    check_readiness ~pool ?shutdown
      ~redactor:(Telemetry.redactor telemetry)
      ~timeout_s:config.readyz_timeout_s ()
  with
  | Ready { db_latency_ms } ->
      let payload =
        `Assoc
          [
            ("schemaVersion", `Int 1);
            ("status", `String "ok");
            ("draining", `Bool false);
            ( "checks",
              `Assoc
                [ ("shutdown", `String "running"); ("database", `String "ok") ]
            );
            ("dbLatencyMs", `Float db_latency_ms);
          ]
      in
      json_for_get_or_head ~status:Camavel_http.Status.ok req payload
  | Draining ->
      let payload =
        `Assoc
          [
            ("schemaVersion", `Int 1);
            ("status", `String "draining");
            ("draining", `Bool true);
            ( "checks",
              `Assoc
                [
                  ("shutdown", `String "draining");
                  ("database", `String "skipped");
                ] );
          ]
      in
      json_for_get_or_head ~status:Camavel_http.Status.service_unavailable
        ~extra_headers:[ ("Connection", "close") ]
        req payload
  | Db_unhealthy { scrubbed_reason } ->
      Telemetry.Log.warn ~component:"health.readyz"
        ~event:"health.readyz.db_unhealthy"
        ~fields:[ ("reason", `String scrubbed_reason) ]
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
                  ("shutdown", `String "running");
                  ("database", `String "unhealthy");
                ] );
          ]
      in
      json_for_get_or_head ~status:Camavel_http.Status.service_unavailable req
        payload

let extract_bearer_token req =
  match Camavel_http.Request.header req "Authorization" with
  | None -> None
  | Some raw ->
      let trimmed = String.trim raw in
      let len = String.length trimmed in
      if len > 7 then
        let prefix = String.lowercase_ascii (String.sub trimmed 0 7) in
        if String.equal prefix "bearer " then
          let tok = String.trim (String.sub trimmed 7 (len - 7)) in
          if String.length tok > 0 then Some tok else None
        else None
      else None

let contains_substring_ci ~haystack ~needle =
  let h = String.lowercase_ascii haystack in
  let n = String.lowercase_ascii needle in
  let hlen = String.length h in
  let nlen = String.length n in
  if nlen = 0 then true
  else if nlen > hlen then false
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub h i nlen = n then true
      else loop (i + 1)
    in
    loop 0

let wants_json_metrics req =
  match Camavel_http.Request.query_param req "format" with
  | Some fmt when String.equal (String.lowercase_ascii (String.trim fmt)) "json"
    ->
      true
  | _ -> (
      match Camavel_http.Request.header req "Accept" with
      | Some accept ->
          contains_substring_ci ~haystack:accept ~needle:"application/json"
      | None -> false)

let metrics_response ~pool ~telemetry ~(config : config) req =
  match config.metrics_bearer_token with
  | None ->
      Camavel_http.Response.json Camavel_http.Status.not_found
        (`Assoc [ ("error", `String "not_found") ])
      |> Camavel_http.Response.with_header "Cache-Control" "no-store, private"
  | Some expected ->
      let authorized =
        match extract_bearer_token req with
        | None -> false
        | Some raw_tok -> (
            match Secret.of_nonempty_token raw_tok with
            | Ok candidate -> Secret.equal expected candidate
            | Error `Empty -> false)
      in
      if not authorized then
        Camavel_http.Response.json Camavel_http.Status.unauthorized
          (`Assoc [ ("error", `String "unauthorized") ])
        |> Camavel_http.Response.with_header "WWW-Authenticate" "Bearer"
        |> Camavel_http.Response.with_header "Cache-Control" "no-store, private"
      else
        let snap =
          Telemetry.metrics_snapshot ~pool ~include_queue_lag:true
            ~queue_lag_timeout_s:config.readyz_timeout_s telemetry
        in
        if wants_json_metrics req then
          Camavel_http.Response.json Camavel_http.Status.ok
            (Telemetry.Metrics.snapshot_to_yojson snap)
          |> Camavel_http.Response.with_header "Cache-Control"
               "no-store, private"
        else
          let body = Telemetry.Metrics.snapshot_to_prometheus snap in
          let headers =
            Camavel_http.Headers.of_list
              [
                ("Content-Type", "text/plain; version=0.0.4; charset=utf-8");
                ("Cache-Control", "no-store, private");
              ]
          in
          Camavel_http.Response.make ~headers Camavel_http.Status.ok
            (Camavel_http.Body.String body)

let middleware ~pool ?shutdown ~telemetry ~config next req =
  match (Camavel_http.Request.meth req, Camavel_http.Request.path req) with
  | ( (Camavel_shared.Route.Method.GET | Camavel_shared.Route.Method.HEAD),
      "/healthz" ) ->
      healthz_response ~telemetry ~config req
  | ( (Camavel_shared.Route.Method.GET | Camavel_shared.Route.Method.HEAD),
      "/readyz" ) ->
      readyz_response ~pool ?shutdown ~telemetry ~config req
  | Camavel_shared.Route.Method.GET, "/metrics" ->
      metrics_response ~pool ~telemetry ~config req
  | _ -> next req
