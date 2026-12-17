(* MIT License. Feature tests for end-to-end observability, correlation IDs,
   metrics, production errorRef boundaries, and /healthz + /readyz probes
   across SQLite 3 and PostgreSQL 16. *)

module Http = Camavel_http
module Db = Camavel_db
module T = Camavel.Telemetry
module Eb = Camavel.Error_boundary
module Cfg = Camavel.Config

let migrations_dir () =
  let candidates =
    [
      "../../database/migrations";
      "starter/database/migrations";
      "database/migrations";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some d -> d
  | None -> failwith "Could not locate starter database/migrations"

let starter_app_bin () =
  let candidates =
    [
      "../../bin/main.exe";
      "starter/bin/main.exe";
      "_build/default/starter/bin/main.exe";
      "_build/default/bin/main.exe";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some p -> p
  | None -> failwith "Could not locate starter/bin/main.exe"

let contains_substring ~haystack ~needle =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 || nlen > hlen then false
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub haystack i nlen = needle then true
      else loop (i + 1)
    in
    loop 0

let is_error_ref s =
  String.length s = 36
  && String.starts_with ~prefix:"err_" s
  &&
  let rec loop i =
    if i >= 36 then true
    else match s.[i] with '0' .. '9' | 'a' .. 'f' -> loop (i + 1) | _ -> false
  in
  loop 4

let make_env ~sw ~stdenv ?(app_env = Cfg.App_env.Test) ?database_url
    ?readyz_timeout_s ?metrics_bearer_token ?shutdown ?telemetry pool =
  let cfg =
    Cfg.make_test ~app_env ?database_url ?readyz_timeout_s ?metrics_bearer_token
      ()
  in
  let clock = (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let executor_pool =
    Eio.Executor_pool.create ~sw ~domain_count:1 (Eio.Stdenv.domain_mgr stdenv)
  in
  Camavel.Env.make ~config:cfg ~clock ~fs:stdenv#fs ~net:stdenv#net
    ~executor_pool ~db:pool ?telemetry ?shutdown ()

let session_count pool =
  let req =
    Caqti_request.Infix.(
      (Caqti_type.unit ->! Caqti_type.int64) @@ "SELECT COUNT(*) FROM sessions")
  in
  Int64.to_int (Db.Query.On_pool.find ~name:"test.count_sessions" pool req ())

(* ---- 1. End_to_end_http_db_worker_correlation_dual_db ---- *)

let run_end_to_end_correlation ~sw ~stdenv ~(pool : Db.Pool.t)
    ~(dialect : Db.Dialect.t) =
  let clock = (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let cfg = Cfg.make_test () in
  let telemetry = T.create ~clock ~config:cfg () in
  let logs_mu = Mutex.create () in
  let log_lines : string list ref = ref [] in
  let db_spans : T.Hooks.db_span list ref = ref [] in
  let prev_reporter = Logs.reporter () in
  let prev_level = Logs.level () in
  T.set_hooks telemetry
    { T.Hooks.noop with on_db_query = (fun sp -> db_spans := sp :: !db_spans) };
  T.install_process_hooks telemetry;
  Fun.protect
    ~finally:(fun () ->
      Db.Observer.set_telemetry_hook None;
      Db.Jobs.set_enqueue_hook None;
      Logs.set_reporter prev_reporter;
      Logs.set_level prev_level)
    (fun () ->
      let reporter =
        T.Log.make_json_reporter ~clock ~redactor:(T.redactor telemetry)
          ~output:(fun line ->
            Mutex.lock logs_mu;
            Fun.protect
              ~finally:(fun () -> Mutex.unlock logs_mu)
              (fun () -> log_lines := line :: !log_lines))
          ()
      in
      Logs.set_reporter reporter;
      Logs.set_level (Some Logs.Debug);

      let incoming_cid = "req-e2e-7f2a99" in
      let incoming_trace_id = "4bf92f3577b34da6a3ce929d0e0e4736" in
      let incoming_tp =
        Printf.sprintf "00-%s-00f067aa0ba902b7-01" incoming_trace_id
      in
      let observed_worker_ctx : Db.Trace_context.t option ref = ref None in
      let observed_retry_ctx : Db.Trace_context.t option ref = ref None in
      let should_fail_first = ref true in
      let upcaster_saw_meta = ref false in

      (* Versioned job with upcaster v1 -> v2 and strict single-key decoder *)
      let v1_to_v2 json =
        match json with
        | `Assoc kvs -> (
            if List.mem_assoc "_camavel_meta" kvs then upcaster_saw_meta := true;
            if List.length kvs <> 1 then
              Error "upcaster expected exact 1 key without _camavel_meta"
            else
              match List.assoc_opt "item" kvs with
              | Some (`String s) -> Ok (`Assoc [ ("item_v2", `String s) ])
              | _ -> Error "missing item")
        | _ -> Error "expected object"
      in
      let strict_job_spec =
        Db.Jobs.make_spec ~name:"test.strict_corr_job" ~payload_version:2
          ~upcasters:[ (1, v1_to_v2) ]
          ~max_attempts:1 ~contract:Camavel_shared.Contract.string
          ~encode_json:(fun s -> `Assoc [ ("item_v2", `String s) ])
          ~decode_json:(function
            | `Assoc [ ("item_v2", `String s) ] -> Ok s
            | other ->
                Error
                  ("strict decoder rejected unexpected keys: "
                  ^ Yojson.Safe.to_string other))
          ~handler:(fun _pool _item ->
            if !should_fail_first then (
              should_fail_first := false;
              observed_worker_ctx := T.Correlation_id.current_trace_context ();
              Error "forced first-run failure for dead-letter retry check")
            else (
              observed_retry_ctx := T.Correlation_id.current_trace_context ();
              Ok ()))
          ()
      in

      (* Also enqueue a v1 job row directly with _camavel_meta to exercise upcaster *)
      let v1_enqueue_spec =
        Db.Jobs.make_spec ~name:"test.strict_corr_job" ~payload_version:1
          ~max_attempts:1 ~contract:Camavel_shared.Contract.string
          ~encode_json:(fun s -> `Assoc [ ("item", `String s) ])
          ~decode_json:(fun _ -> Ok "")
          ~handler:(fun _ _ -> Ok ())
          ()
      in

      (* Mail mailable queued through Camavel.Mail.queue *)
      let mail_mailable =
        Camavel.Mail.Mailable.make ~name:"test.corr_mail"
          ~contract:Camavel_shared.Contract.string
          ~envelope:(fun email ->
            match Camavel.Mail.Address.make email with
            | Error _ -> Error (`Invalid_recipient email)
            | Ok addr ->
                Camavel.Mail.Envelope.make ~to_:[ addr ]
                  ~subject:"Correlated mail" ())
          ~render_html:(fun _ctx _email ->
            Camavel_html.p [] [ Camavel_html.text "Hello correlated worker" ])
          ~render_text:(fun _ctx _email -> "Hello correlated worker")
          ()
      in
      let mail_handler_ctx : Db.Trace_context.t option ref = ref None in
      let mail_capture_dir =
        Filename.temp_file "camavel_obs_mail_" "" |> fun p ->
        (try Unix.unlink p with Unix.Unix_error _ -> ());
        Unix.mkdir p 0o700;
        p
      in
      let mail_svc =
        let base =
          Camavel.Mail.capture_local ~fs:stdenv#fs ~clock ~dir:mail_capture_dir
        in
        {
          base with
          Camavel.Mail.send =
            (fun msg ->
              mail_handler_ctx := T.Correlation_id.current_trace_context ();
              base.send msg);
        }
      in
      let mail_job_spec =
        Camavel.Mail.Outbox.job_spec ~config:cfg ~mail:mail_svc mail_mailable
      in

      let http_span_id_ref = ref "" in
      let http_handler =
        T.http_middleware telemetry (fun _req ->
            let ctx = Option.get (T.Correlation_id.current_trace_context ()) in
            http_span_id_ref := ctx.span_id;
            let _ =
              Db.Tx.transaction pool (fun tx ->
                  ignore (Db.Jobs.enqueue tx v1_enqueue_spec "payload-alpha");
                  ignore (Camavel.Mail.queue tx mail_mailable "ada@example.com");
                  Ok ())
            in
            Http.Response.text Http.Status.ok "queued")
      in
      let req =
        Http.Request.make ~meth:POST ~target:"/trigger-jobs"
          ~headers:
            [ ("X-Request-Id", incoming_cid); ("traceparent", incoming_tp) ]
          ()
      in
      let resp = http_handler req in
      Alcotest.(check int) "HTTP trigger 200" 200 (Http.Response.status resp);
      Alcotest.(check (option string))
        "HTTP echoes X-Request-Id" (Some incoming_cid)
        (Http.Response.header resp "X-Request-Id");

      (* Verify DB spans emitted during HTTP transaction carried correlationId + parent_span_id *)
      let matched_db_spans =
        List.filter
          (fun (sp : T.Hooks.db_span) ->
            String.equal sp.correlation_id incoming_cid
            && sp.trace_id = Some incoming_trace_id
            && sp.parent_span_id = Some !http_span_id_ref)
          !db_spans
      in
      Alcotest.(check bool)
        "Db.Tx spans carry incoming correlationId and HTTP parent_span_id" true
        (List.length matched_db_spans >= 2);

      (* Run Worker to process strict_job (fails -> dead-letter) and mail_job (succeeds) *)
      let reg = Db.Jobs.Registry.create () in
      Db.Jobs.Registry.register reg strict_job_spec;
      Db.Jobs.Registry.register reg mail_job_spec;
      let run_worker_max n =
        let wcfg =
          Db.Worker.default_config ~queues:[ "default"; "mail" ] ~concurrency:1
            ~max_jobs:n ~enable_pg_listen:false ~poll_interval_s:0.05
            ~around_handler:(T.worker_around_handler telemetry)
            ~on_job_event:(T.worker_on_job_event telemetry)
            dialect
        in
        Db.Worker.run ~sw ~clock ~pool ~registry:reg ~config:wcfg ()
      in
      let s1 = run_worker_max 2 in
      Alcotest.(check int) "first worker batch claimed 2" 2 s1.claimed;
      Alcotest.(check int) "mail job succeeded" 1 s1.succeeded;
      Alcotest.(check int) "strict job archived failed" 1 s1.failed_archived;
      Alcotest.(check bool)
        "upcaster did not see _camavel_meta" false !upcaster_saw_meta;

      (match !observed_worker_ctx with
      | Some ctx ->
          Alcotest.(check string)
            "worker restored correlationId" incoming_cid ctx.correlation_id;
          Alcotest.(check string)
            "worker restored traceId" incoming_trace_id ctx.trace_id;
          Alcotest.(check (option string))
            "worker linked parentSpanId to HTTP span" (Some !http_span_id_ref)
            ctx.parent_span_id
      | None -> Alcotest.fail "worker handler did not observe trace context");

      (match !mail_handler_ctx with
      | Some ctx ->
          Alcotest.(check string)
            "Mail.queue worker restored correlationId" incoming_cid
            ctx.correlation_id;
          Alcotest.(check string)
            "Mail.queue worker restored traceId" incoming_trace_id ctx.trace_id
      | None -> Alcotest.fail "Mail.queue worker did not observe trace context");

      (* Retry failed job from failed_jobs and verify _camavel_meta survived *)
      let failed = Db.Failed_jobs.list pool () in
      Alcotest.(check int) "1 failed job recorded" 1 (List.length failed);
      let fj = List.hd failed in
      Alcotest.(check bool)
        "failed_jobs.payload preserved _camavel_meta" true
        (contains_substring ~haystack:fj.payload_json ~needle:"_camavel_meta");
      (match Db.Failed_jobs.retry_one pool ~failed_job_id:fj.id () with
      | Ok _ -> ()
      | Error (`Not_found _) -> Alcotest.fail "failed_jobs.retry_one not found");

      let s2 = run_worker_max 1 in
      Alcotest.(check int) "retried job succeeded" 1 s2.succeeded;
      (match !observed_retry_ctx with
      | Some ctx ->
          Alcotest.(check string)
            "retried job preserved originating correlationId" incoming_cid
            ctx.correlation_id;
          Alcotest.(check string)
            "retried job preserved originating traceId" incoming_trace_id
            ctx.trace_id
      | None -> Alcotest.fail "retried job did not observe trace context");

      (* Verify NDJSON logs include HTTP, DB, and worker records sharing incoming_cid *)
      let parsed_logs =
        List.rev !log_lines |> List.map Yojson.Safe.from_string
      in
      let has_component_event comp ev =
        List.exists
          (fun j ->
            String.equal
              Yojson.Safe.Util.(member "correlationId" j |> to_string)
              incoming_cid
            && String.equal
                 Yojson.Safe.Util.(member "component" j |> to_string)
                 comp
            && String.equal Yojson.Safe.Util.(member "event" j |> to_string) ev)
          parsed_logs
      in
      Alcotest.(check bool)
        "NDJSON log has correlated http.request.completed" true
        (has_component_event "http.server" "http.request.completed");
      Alcotest.(check bool)
        "NDJSON log has correlated db.query.completed" true
        (has_component_event "db.query" "db.query.completed");
      Alcotest.(check bool)
        "NDJSON log has correlated job.enqueued" true
        (has_component_event "jobs.queue" "job.enqueued");
      Alcotest.(check bool)
        "NDJSON log has correlated job.succeeded" true
        (has_component_event "jobs.worker" "job.succeeded"))

(* ---- 2. Metrics_prometheus_and_json_dual_db ---- *)

let run_metrics_dual_db ~sw ~stdenv ~(pool : Db.Pool.t)
    ~dialect:(_ : Db.Dialect.t) =
  let clock = (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let bearer_tok =
    Result.get_ok
      (Camavel.Secret.of_nonempty_token "ops_metrics_secret_token_9911")
  in
  let env = make_env ~sw ~stdenv ~metrics_bearer_token:bearer_tok pool in
  let telemetry = env.telemetry in
  T.install_process_hooks telemetry;
  Fun.protect
    ~finally:(fun () ->
      Db.Observer.set_telemetry_hook None;
      Db.Jobs.set_enqueue_hook None)
    (fun () ->
      (* Enqueue a ready job so queue_lag_stats observes ready_depth >= 1 *)
      let dummy_spec =
        Db.Jobs.make_spec ~name:"test.metrics_lag_job"
          ~contract:Camavel_shared.Contract.string
          ~encode_json:(fun s -> `Assoc [ ("k", `String s) ])
          ~decode_json:(fun _ -> Ok "")
          ~handler:(fun _ _ -> Ok ())
          ()
      in
      ignore
        (Db.Tx.transaction pool (fun tx ->
             ignore (Db.Jobs.enqueue tx dummy_spec "lag");
             Ok ()));

      (* Check in-flight HTTP gauge increments mid-request and returns to 0 *)
      let observed_in_flight = ref 0 in
      let scrubber = Eb.make_scrubber env.config in
      let health_cfg =
        Camavel.Health.default_config ~service_name:"camavel-test"
          ~readyz_timeout_s:1.0 ~metrics_bearer_token:bearer_tok ()
      in
      let app =
        T.http_middleware telemetry
          (Eb.wrap ~app_env:Cfg.App_env.Production ~clock ~scrubber ~telemetry
             (Camavel.Health.middleware ~pool ~telemetry ~config:health_cfg
                (fun req ->
                  match Http.Request.path req with
                  | "/ok" ->
                      observed_in_flight :=
                        (T.metrics_snapshot telemetry).http_requests_in_flight;
                      Http.Response.text Http.Status.ok "ok"
                  | "/redir" -> Http.Response.redirect "/ok"
                  | "/missing" -> Http.Response.empty Http.Status.not_found
                  | "/boom" -> failwith "metrics 500 boom"
                  | _ -> Http.Response.empty Http.Status.not_found)))
      in
      ignore (app (Http.Request.make ~meth:GET ~target:"/ok" ()));
      ignore (app (Http.Request.make ~meth:GET ~target:"/redir" ()));
      ignore (app (Http.Request.make ~meth:GET ~target:"/missing" ()));
      ignore (app (Http.Request.make ~meth:GET ~target:"/boom" ()));
      Alcotest.(check int)
        "http_requests_in_flight was 1 during request" 1 !observed_in_flight;
      let snap = T.metrics_snapshot ~pool ~include_queue_lag:true telemetry in
      Alcotest.(check int)
        "http_requests_in_flight returned to 0" 0 snap.http_requests_in_flight;
      Alcotest.(check int) "2xx count" 1 snap.http_requests_2xx_total;
      Alcotest.(check int) "3xx count" 1 snap.http_requests_3xx_total;
      Alcotest.(check int) "4xx count" 1 snap.http_requests_4xx_total;
      Alcotest.(check int) "5xx count" 1 snap.http_requests_5xx_total;
      Alcotest.(check int)
        "unhandled exception counter" 1 snap.http_unhandled_exceptions_total;
      (match snap.pool with
      | Some p ->
          Alcotest.(check bool) "pool max_size > 0" true (p.max_size > 0);
          Alcotest.(check bool)
            "pool saturation_ratio in [0, 1]" true
            (p.saturation_ratio >= 0.0 && p.saturation_ratio <= 1.0)
      | None -> Alcotest.fail "expected pool snapshot");
      (match snap.queue with
      | Some q ->
          Alcotest.(check bool)
            "queue ready_depth >= 1" true (q.ready_depth >= 1);
          Alcotest.(check bool)
            "queue oldest_lag_seconds >= 0.0" true
            (q.oldest_lag_seconds >= 0.0)
      | None -> Alcotest.fail "expected queue lag snapshot");

      (* GET /metrics disabled -> 404 *)
      let disabled_cfg =
        Camavel.Health.default_config ~service_name:"camavel-test" ()
      in
      let resp_404 =
        Camavel.Health.metrics_response ~pool ~telemetry ~config:disabled_cfg
          (Http.Request.make ~meth:GET ~target:"/metrics" ())
      in
      Alcotest.(check int)
        "metrics 404 when bearer token unset" 404
        (Http.Response.status resp_404);

      (* GET /metrics missing or wrong bearer token -> 401 + WWW-Authenticate *)
      let resp_401_missing =
        app (Http.Request.make ~meth:GET ~target:"/metrics" ())
      in
      Alcotest.(check int)
        "metrics 401 without Authorization" 401
        (Http.Response.status resp_401_missing);
      Alcotest.(check (option string))
        "401 WWW-Authenticate: Bearer" (Some "Bearer")
        (Http.Response.header resp_401_missing "WWW-Authenticate");

      let resp_401_wrong =
        app
          (Http.Request.make ~meth:GET ~target:"/metrics"
             ~headers:[ ("Authorization", "Bearer wrong_token_value") ]
             ())
      in
      Alcotest.(check int)
        "metrics 401 with wrong token" 401
        (Http.Response.status resp_401_wrong);

      (* GET /metrics with valid bearer -> Prometheus 0.0.4 text *)
      let resp_prom =
        app
          (Http.Request.make ~meth:GET ~target:"/metrics"
             ~headers:
               [ ("Authorization", "Bearer ops_metrics_secret_token_9911") ]
             ())
      in
      Alcotest.(check int)
        "metrics Prometheus 200" 200
        (Http.Response.status resp_prom);
      Alcotest.(check (option string))
        "metrics Prometheus Content-Type"
        (Some "text/plain; version=0.0.4; charset=utf-8")
        (Http.Response.header resp_prom "Content-Type");
      let prom_body = Http.Response.body_string resp_prom in
      List.iter
        (fun needle ->
          Alcotest.(check bool)
            ("Prometheus output contains " ^ needle)
            true
            (contains_substring ~haystack:prom_body ~needle))
        [
          "# HELP camavel_http_requests_in_flight";
          "# TYPE camavel_http_requests_total counter";
          "camavel_http_requests_total{status_class=\"2xx\"}";
          "camavel_http_unhandled_exceptions_total 1";
          "camavel_db_pool_saturation_ratio";
          "camavel_jobs_ready_depth 1";
          "camavel_jobs_oldest_lag_seconds";
        ];

      (* GET /metrics?format=json and Accept: application/json -> schemaVersion 1 JSON *)
      let resp_json =
        app
          (Http.Request.make ~meth:GET ~target:"/metrics?format=json"
             ~headers:
               [ ("Authorization", "Bearer ops_metrics_secret_token_9911") ]
             ())
      in
      Alcotest.(check int)
        "metrics JSON 200" 200
        (Http.Response.status resp_json);
      let j = Yojson.Safe.from_string (Http.Response.body_string resp_json) in
      Alcotest.(check int)
        "metrics JSON schemaVersion = 1" 1
        Yojson.Safe.Util.(member "schemaVersion" j |> to_int);
      Alcotest.(check int)
        "metrics JSON jobsReadyDepth >= 1" 1
        Yojson.Safe.Util.(member "queue" j |> member "readyDepth" |> to_int))

(* ---- 3. Production_error_ref_and_redaction ---- *)

let test_production_error_ref_and_redaction () =
  Printexc.record_backtrace true;
  Eio_main.run @@ fun _stdenv ->
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_765_027_209.804;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let app_key_raw = "P9xM2kQ7vL4nR8tW1zB5cF3hJ6yD0sXe" in
  let db_pw = "ProdPgSuperSecret_7788!" in
  let db_url =
    Printf.sprintf "postgresql://prod_user:%s@db.internal:5432/prod_app" db_pw
  in
  let cfg =
    Cfg.make_test ~app_env:Cfg.App_env.Production ~app_key_raw
      ~database_url:db_url ()
  in
  let telemetry = T.create ~clock ~config:cfg () in
  let scrubber = Eb.make_scrubber cfg in
  let ndjson_logs : string list ref = ref [] in
  let prev_reporter = Logs.reporter () in
  let prev_level = Logs.level () in
  Fun.protect
    ~finally:(fun () ->
      Logs.set_reporter prev_reporter;
      Logs.set_level prev_level)
    (fun () ->
      Logs.set_reporter
        (T.Log.make_json_reporter ~clock ~redactor:(T.redactor telemetry)
           ~output:(fun line -> ndjson_logs := line :: !ndjson_logs)
           ());
      Logs.set_level (Some Logs.Info);

      let boom_app =
        T.http_middleware telemetry
          (Eb.wrap ~app_env:Cfg.App_env.Production ~clock ~scrubber ~telemetry
             (fun req ->
               if String.equal (Http.Request.path req) "/cancel" then
                 raise (Eio.Cancel.Cancelled (Failure "request cancelled"))
               else
                 failwith
                   (Printf.sprintf
                      "DB failed on %s key=%s SELECT password_hash FROM users \
                       WHERE id = '1'"
                      db_url app_key_raw)))
      in

      (* Eio.Cancel.Cancelled re-raised untouched *)
      let cancelled =
        try
          ignore (boom_app (Http.Request.make ~meth:GET ~target:"/cancel" ()));
          false
        with Eio.Cancel.Cancelled _ -> true
      in
      Alcotest.(check bool) "Cancelled re-raised untouched" true cancelled;
      Alcotest.(check int)
        "Cancelled does not increment unhandled exception counter" 0
        (T.metrics_snapshot telemetry).http_unhandled_exceptions_total;

      (* JSON API, Inertia, and HTML 500 responses *)
      let req_api =
        Http.Request.make ~meth:GET ~target:"/api/boom"
          ~headers:[ ("X-Request-Id", "req-prod-9912") ]
          ()
      in
      let resp_api = boom_app req_api in
      Alcotest.(check int) "API 500" 500 (Http.Response.status resp_api);
      let ref1 = Option.get (Http.Response.header resp_api "X-Error-Ref") in
      Alcotest.(check bool)
        "ref1 matches ^err_[0-9a-f]{32}$" true (is_error_ref ref1);
      Alcotest.(check (option string))
        "API echoes X-Request-Id" (Some "req-prod-9912")
        (Http.Response.header resp_api "X-Request-Id");
      let api_json =
        Yojson.Safe.from_string (Http.Response.body_string resp_api)
      in
      Alcotest.(check (list string))
        "strict 3-key production JSON payload"
        [ "correlationId"; "error"; "errorRef" ]
        (Yojson.Safe.Util.keys api_json |> List.sort String.compare);
      Alcotest.(check string)
        "JSON errorRef" ref1
        Yojson.Safe.Util.(member "errorRef" api_json |> to_string);
      Alcotest.(check string)
        "JSON correlationId" "req-prod-9912"
        Yojson.Safe.Util.(member "correlationId" api_json |> to_string);

      let req_inertia =
        Http.Request.make ~meth:POST ~target:"/posts"
          ~headers:
            [ ("X-Inertia", "true"); ("X-Request-Id", "req-prod-inertia") ]
          ()
      in
      let resp_inertia = boom_app req_inertia in
      let ref2 = Option.get (Http.Response.header resp_inertia "X-Error-Ref") in
      Alcotest.(check bool)
        "distinct CSPRNG errorRef values" true
        (is_error_ref ref2 && not (String.equal ref1 ref2));

      let req_html =
        Http.Request.make ~meth:GET ~target:"/boom-page"
          ~headers:[ ("X-Request-Id", "req-prod-html") ]
          ()
      in
      let resp_html = boom_app req_html in
      Alcotest.(check int) "HTML 500" 500 (Http.Response.status resp_html);
      let ref3 = Option.get (Http.Response.header resp_html "X-Error-Ref") in
      let html_body = Http.Response.body_string resp_html in
      Alcotest.(check bool)
        "HTML contains errorRef and correlationId" true
        (contains_substring ~haystack:html_body ~needle:ref3
        && contains_substring ~haystack:html_body ~needle:"req-prod-html");
      List.iter
        (fun forbidden ->
          Alcotest.(check bool)
            ("HTML 500 does not leak " ^ forbidden)
            false
            (contains_substring ~haystack:html_body ~needle:forbidden))
        [ db_pw; app_key_raw; "SELECT password_hash"; "Failure"; "Raised at" ];

      (* Server NDJSON log contains scrubbed backtrace, errorRef, correlationId, and no raw secrets *)
      let err_logs =
        List.rev !ndjson_logs
        |> List.map Yojson.Safe.from_string
        |> List.filter (fun j ->
            String.equal
              Yojson.Safe.Util.(member "event" j |> to_string)
              "http.unhandled_exception")
      in
      Alcotest.(check int)
        "3 unhandled exception NDJSON logs" 3 (List.length err_logs);
      let first_log = List.hd err_logs in
      Alcotest.(check string)
        "NDJSON errorRef matches X-Error-Ref" ref1
        Yojson.Safe.Util.(member "errorRef" first_log |> to_string);
      Alcotest.(check string)
        "NDJSON correlationId matches X-Request-Id" "req-prod-9912"
        Yojson.Safe.Util.(member "correlationId" first_log |> to_string);
      let raw_log_str = Yojson.Safe.to_string first_log in
      Alcotest.(check bool)
        "NDJSON error log does not leak DB password or APP_KEY" true
        ((not (contains_substring ~haystack:raw_log_str ~needle:db_pw))
        && (not (contains_substring ~haystack:raw_log_str ~needle:app_key_raw))
        && contains_substring ~haystack:raw_log_str ~needle:"<REDACTED>"))

(* ---- 4. Healthz_liveness_isolation ---- *)

let run_healthz_isolation ~sw ~stdenv ~(pool : Db.Pool.t)
    ~dialect:(_ : Db.Dialect.t) =
  let clock = (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  Camavel.Shutdown.with_graceful_shutdown ~sw ~clock ~handle_signals:false
    ~drain_timeout_s:2.0 (fun shutdown ->
      let env = make_env ~sw ~stdenv ~shutdown pool in
      let handler = Starter_app.Application.make_handler env in
      let before_sessions = session_count pool in
      let resp_get =
        Camavel_test.Query_counter.with_max_queries ~label:"healthz_get" ~max:0
          (fun () ->
            handler
              (Http.Request.make_test ~sw
                 ~headers:[ ("X-Request-Id", "probe-healthz-1") ]
                 GET "/healthz"))
      in
      Alcotest.(check int)
        "GET /healthz 200" 200
        (Http.Response.status resp_get);
      Alcotest.(check (option string))
        "GET /healthz Cache-Control"
        (Some "no-store, no-cache, must-revalidate")
        (Http.Response.header resp_get "Cache-Control");
      Alcotest.(check (option string))
        "GET /healthz echoes X-Request-Id" (Some "probe-healthz-1")
        (Http.Response.header resp_get "X-Request-Id");
      Alcotest.(check (list string))
        "GET /healthz emits zero Set-Cookie headers" []
        (Http.Headers.get_all (Http.Response.headers resp_get) "Set-Cookie");
      let j = Yojson.Safe.from_string (Http.Response.body_string resp_get) in
      Alcotest.(check int)
        "healthz schemaVersion" 1
        Yojson.Safe.Util.(member "schemaVersion" j |> to_int);
      Alcotest.(check string)
        "healthz status ok" "ok"
        Yojson.Safe.Util.(member "status" j |> to_string);
      Alcotest.(check int)
        "sessions table untouched after GET /healthz" before_sessions
        (session_count pool);

      (* HEAD /healthz *)
      let resp_head =
        Camavel_test.Query_counter.with_max_queries ~label:"healthz_head" ~max:0
          (fun () -> handler (Http.Request.make_test ~sw HEAD "/healthz"))
      in
      Alcotest.(check int)
        "HEAD /healthz 200" 200
        (Http.Response.status resp_head);
      Alcotest.(check string)
        "HEAD /healthz empty body" ""
        (Http.Response.body_string resp_head);

      (* Remains 200 OK during draining and DB pool outage *)
      Camavel.Shutdown.trigger shutdown;
      Db.Pool.drain pool ~timeout_s:0.5;
      let resp_draining = handler (Http.Request.make_test ~sw GET "/healthz") in
      Alcotest.(check int)
        "GET /healthz stays 200 OK during draining and DB pool drain" 200
        (Http.Response.status resp_draining))

(* ---- 5. Readyz_db_probe_and_outage_dual_db ---- *)

let run_readyz_dual_db ~sw ~stdenv ~(pool : Db.Pool.t)
    ~dialect:(_ : Db.Dialect.t) =
  let clock = (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let env = make_env ~sw ~stdenv ~readyz_timeout_s:0.25 pool in
  let handler = Starter_app.Application.make_handler env in
  let before_sessions = session_count pool in
  let resp_ok =
    handler
      (Http.Request.make_test ~sw
         ~headers:[ ("X-Request-Id", "probe-readyz-ok") ]
         GET "/readyz")
  in
  Alcotest.(check int)
    "healthy GET /readyz 200" 200
    (Http.Response.status resp_ok);
  Alcotest.(check (list string))
    "readyz emits zero Set-Cookie headers" []
    (Http.Headers.get_all (Http.Response.headers resp_ok) "Set-Cookie");
  Alcotest.(check int)
    "sessions table untouched after GET /readyz" before_sessions
    (session_count pool);
  let j_ok = Yojson.Safe.from_string (Http.Response.body_string resp_ok) in
  Alcotest.(check string)
    "readyz status ok" "ok"
    Yojson.Safe.Util.(member "status" j_ok |> to_string);
  Alcotest.(check string)
    "readyz checks.database ok" "ok"
    Yojson.Safe.Util.(member "checks" j_ok |> member "database" |> to_string);

  (* Wedged pool slots: hold all pool slots open concurrently, verify /readyz flips within timeout *)
  let max_slots = Db.Pool.max_size pool in
  let release_p, release_u = Eio.Promise.create () in
  let held_count = Atomic.make 0 in
  let all_held_p, all_held_u = Eio.Promise.create () in
  Eio.Switch.run (fun wedge_sw ->
      for _ = 1 to max_slots do
        Eio.Fiber.fork ~sw:wedge_sw (fun () ->
            ignore
              (Db.Tx.transaction ~sqlite_mode:`Deferred pool (fun _tx ->
                   if Atomic.fetch_and_add held_count 1 + 1 = max_slots then
                     Eio.Promise.resolve all_held_u ();
                   Eio.Promise.await release_p;
                   Ok ())))
      done;
      Eio.Promise.await all_held_p;
      let t0 = Eio.Time.now clock in
      let resp_wedged = handler (Http.Request.make_test ~sw GET "/readyz") in
      let elapsed_s = Eio.Time.now clock -. t0 in
      Eio.Promise.resolve release_u ();
      Alcotest.(check int)
        "wedged pool GET /readyz 503" 503
        (Http.Response.status resp_wedged);
      Alcotest.(check bool)
        "wedged pool /readyz bounded within 1.0s" true (elapsed_s < 1.0);
      let j_w =
        Yojson.Safe.from_string (Http.Response.body_string resp_wedged)
      in
      Alcotest.(check string)
        "wedged status db_unhealthy" "db_unhealthy"
        Yojson.Safe.Util.(member "status" j_w |> to_string));

  (* Unreachable PostgreSQL URL with password -> 503 without leaking credentials *)
  let dead_pw = "DeadDbSecretPass_5544!" in
  let dead_url_str =
    Printf.sprintf "postgresql://app:%s@127.0.0.1:1/dead_db" dead_pw
  in
  let dead_pool_cfg =
    Db.Pool.default_config ~max_size:1 ~acquire_timeout_s:0.25
      (Uri.of_string dead_url_str)
  in
  Db.Pool.with_pool ~sw ~clock ~stdenv ~config:dead_pool_cfg (fun dead_pool ->
      let dead_env =
        make_env ~sw ~stdenv ~database_url:dead_url_str ~readyz_timeout_s:0.25
          dead_pool
      in
      let dead_handler = Starter_app.Application.make_handler dead_env in
      let warn_logs : string list ref = ref [] in
      let prev_rep = Logs.reporter () in
      let prev_lvl = Logs.level () in
      Fun.protect
        ~finally:(fun () ->
          Logs.set_reporter prev_rep;
          Logs.set_level prev_lvl)
        (fun () ->
          Logs.set_reporter
            (T.Log.make_json_reporter ~clock
               ~redactor:(T.redactor dead_env.telemetry)
               ~output:(fun l -> warn_logs := l :: !warn_logs)
               ());
          Logs.set_level (Some Logs.Warning);
          let resp_dead =
            dead_handler (Http.Request.make_test ~sw GET "/readyz")
          in
          Alcotest.(check int)
            "unreachable DB GET /readyz 503" 503
            (Http.Response.status resp_dead);
          let body = Http.Response.body_string resp_dead in
          Alcotest.(check bool)
            "503 body does not leak DATABASE_URL password" false
            (contains_substring ~haystack:body ~needle:dead_pw);
          let all_logs = String.concat "\n" !warn_logs in
          Alcotest.(check bool)
            "warn log does not leak DATABASE_URL password" false
            (contains_substring ~haystack:all_logs ~needle:dead_pw)))

(* ---- 6. Readyz_sigterm_draining_transition ---- *)

let pick_ephemeral_port () =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> try Unix.close sock with Unix.Unix_error _ -> ())
    (fun () ->
      Unix.setsockopt sock Unix.SO_REUSEADDR true;
      Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
      match Unix.getsockname sock with
      | Unix.ADDR_INET (_, port) -> port
      | _ -> failwith "unexpected sockaddr")

let http_get_raw ~net ~port ~target =
  Eio.Switch.run (fun conn_sw ->
      let addr = `Tcp (Eio.Net.Ipaddr.V4.loopback, port) in
      let flow = Eio.Net.connect ~sw:conn_sw net addr in
      let req_str =
        Printf.sprintf
          "GET %s HTTP/1.1\r\nHost: 127.0.0.1:%d\r\nConnection: close\r\n\r\n"
          target port
      in
      Eio.Flow.copy_string req_str flow;
      let raw =
        Eio.Buf_read.(parse_exn take_all) flow ~max_size:(1024 * 1024)
      in
      let sep = "\r\n\r\n" in
      let rec find_sep i =
        if i + 4 > String.length raw then None
        else if String.sub raw i 4 = sep then Some i
        else find_sep (i + 1)
      in
      match find_sep 0 with
      | None -> failwith ("malformed HTTP response: " ^ raw)
      | Some idx ->
          let head = String.sub raw 0 idx in
          let body = String.sub raw (idx + 4) (String.length raw - idx - 4) in
          let lines = String.split_on_char '\n' head in
          let status_line = String.trim (List.hd lines) in
          let status_code =
            match String.split_on_char ' ' status_line with
            | _ :: code :: _ -> int_of_string code
            | _ -> failwith ("bad status line: " ^ status_line)
          in
          let headers =
            List.tl lines
            |> List.filter_map (fun line ->
                let l = String.trim line in
                match String.index_opt l ':' with
                | None -> None
                | Some colon ->
                    let k =
                      String.lowercase_ascii
                        (String.trim (String.sub l 0 colon))
                    in
                    let v =
                      String.trim
                        (String.sub l (colon + 1) (String.length l - colon - 1))
                    in
                    Some (k, v))
          in
          (status_code, headers, body))

let test_readyz_sigterm_draining_transition () =
  Camavel_test.Db_harness.skip_unless_sqlite_returning ();
  (* Part A: in-process Shutdown.trigger *)
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  let clock = (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let db_path =
    Filename.temp_file
      (Printf.sprintf "camavel_sigterm_readyz_%d_" (Unix.getpid ()))
      ".sqlite3"
  in
  Fun.protect
    ~finally:(fun () ->
      List.iter
        (fun p -> try Unix.unlink p with Unix.Unix_error _ -> ())
        [ db_path; db_path ^ "-wal"; db_path ^ "-shm" ])
    (fun () ->
      let db_url = "sqlite3://" ^ db_path in
      let mig_cfg =
        {
          Camavel_migrations.Runner.default_config with
          migrations_dir = migrations_dir ();
        }
      in
      (match
         Camavel_migrations.Runner.up ~sw
           ~env:(stdenv :> Caqti_eio.stdenv)
           ~database_url:(Uri.of_string db_url) ~config:mig_cfg
       with
      | Ok _ -> ()
      | Error err ->
          Alcotest.fail
            ("migrate failed: " ^ Camavel_migrations.Runner.error_to_string err));
      let pool_cfg =
        Db.Pool.default_config ~max_size:4 (Uri.of_string db_url)
      in
      Db.Pool.with_pool ~sw ~clock ~stdenv ~config:pool_cfg (fun pool ->
          Camavel.Shutdown.with_graceful_shutdown ~sw ~clock
            ~handle_signals:false ~drain_timeout_s:2.0 (fun shutdown ->
              let env =
                make_env ~sw ~stdenv ~database_url:db_url ~shutdown pool
              in
              let handler = Starter_app.Application.make_handler env in
              let r_before =
                handler (Http.Request.make_test ~sw GET "/readyz")
              in
              Alcotest.(check int)
                "in-process /readyz 200 before trigger" 200
                (Http.Response.status r_before);
              Camavel.Shutdown.trigger shutdown;
              let r_after =
                handler (Http.Request.make_test ~sw GET "/readyz")
              in
              Alcotest.(check int)
                "in-process /readyz 503 after Shutdown.trigger" 503
                (Http.Response.status r_after);
              Alcotest.(check (option string))
                "in-process /readyz Connection: close" (Some "close")
                (Http.Response.header r_after "Connection");
              let j =
                Yojson.Safe.from_string (Http.Response.body_string r_after)
              in
              Alcotest.(check string)
                "in-process /readyz status draining" "draining"
                Yojson.Safe.Util.(member "status" j |> to_string);
              let h_after =
                handler (Http.Request.make_test ~sw GET "/healthz")
              in
              Alcotest.(check int)
                "in-process /healthz stays 200 during draining" 200
                (Http.Response.status h_after)));

      (* Part B: real OS SIGTERM to starter/bin/main.exe *)
      let port = pick_ephemeral_port () in
      let bin = starter_app_bin () in
      let overrides =
        [
          ("APP_ENV", "test");
          ("APP_NAME", "camavel-sigterm-test");
          ("APP_URL", Printf.sprintf "http://127.0.0.1:%d" port);
          ("APP_KEY", "0123456789abcdef0123456789abcdef");
          ("HOST", "127.0.0.1");
          ("PORT", string_of_int port);
          ("DATABASE_URL", db_url);
          ("SHUTDOWN_READINESS_GRACE_SECONDS", "1.5");
          ("SHUTDOWN_DRAIN_SECONDS", "3.0");
          ("CAMAVEL_DOTENV_PATH", "/nonexistent/.env.sigterm");
        ]
      in
      let override_keys = List.map fst overrides in
      let base_env =
        Unix.environment () |> Array.to_list
        |> List.filter (fun entry ->
            match String.index_opt entry '=' with
            | None -> true
            | Some i ->
                let k = String.sub entry 0 i in
                (not (List.mem k override_keys))
                && (not (String.equal k "CAMAVEL_LISTEN_FD"))
                && not (String.equal k "CAMAVEL_READY_FD"))
      in
      let child_env =
        Array.of_list (base_env @ List.map (fun (k, v) -> k ^ "=" ^ v) overrides)
      in
      let devnull_in = Unix.openfile "/dev/null" [ Unix.O_RDONLY ] 0 in
      let devnull_out = Unix.openfile "/dev/null" [ Unix.O_WRONLY ] 0 in
      let pid =
        Fun.protect
          ~finally:(fun () ->
            Unix.close devnull_in;
            Unix.close devnull_out)
          (fun () ->
            Unix.create_process_env bin [| bin |] child_env devnull_in
              devnull_out devnull_out)
      in
      let cleanup_child () =
        try
          match Unix.waitpid [ Unix.WNOHANG ] pid with
          | 0, _ -> (
              (try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ());
              try ignore (Unix.waitpid [] pid) with Unix.Unix_error _ -> ())
          | _ -> ()
        with Unix.Unix_error _ -> ()
      in
      Fun.protect ~finally:cleanup_child (fun () ->
          let net = stdenv#net in
          (* Wait until GET /readyz returns 200 OK *)
          let deadline = Unix.gettimeofday () +. 10.0 in
          let rec wait_ready () =
            if Unix.gettimeofday () > deadline then
              Alcotest.fail
                "Timed out waiting for starter/bin/main.exe /readyz 200";
            match
              try Some (http_get_raw ~net ~port ~target:"/readyz")
              with _ -> None
            with
            | Some (200, _, _) -> ()
            | _ ->
                Eio.Time.sleep clock 0.05;
                wait_ready ()
          in
          wait_ready ();

          (* Send real OS SIGTERM *)
          Unix.kill pid Sys.sigterm;

          (* Poll /readyz immediately during readiness_grace_s *)
          let sigterm_deadline = Unix.gettimeofday () +. 1.4 in
          let rec poll_draining () =
            if Unix.gettimeofday () > sigterm_deadline then
              Alcotest.fail
                "Did not observe 503 draining on /readyz after SIGTERM";
            match
              try Some (http_get_raw ~net ~port ~target:"/readyz")
              with _ -> None
            with
            | Some (503, headers, body) -> (headers, body)
            | _ ->
                Eio.Time.sleep clock 0.02;
                poll_draining ()
          in
          let draining_headers, draining_body = poll_draining () in
          Alcotest.(check (option string))
            "real SIGTERM /readyz emits Connection: close" (Some "close")
            (List.assoc_opt "connection" draining_headers);
          let j_drain = Yojson.Safe.from_string draining_body in
          Alcotest.(check string)
            "real SIGTERM /readyz status is draining" "draining"
            Yojson.Safe.Util.(member "status" j_drain |> to_string);

          (* /healthz stays 200 OK during readiness grace window *)
          let h_status, h_headers, h_body =
            http_get_raw ~net ~port ~target:"/healthz"
          in
          Alcotest.(check int)
            "real SIGTERM /healthz remains 200 OK" 200 h_status;
          Alcotest.(check (option string))
            "real SIGTERM /healthz emits Connection: close" (Some "close")
            (List.assoc_opt "connection" h_headers);
          let j_health = Yojson.Safe.from_string h_body in
          Alcotest.(check string)
            "real SIGTERM /healthz status ok" "ok"
            Yojson.Safe.Util.(member "status" j_health |> to_string);

          (* Wait for graceful process exit 0 *)
          let exit_deadline = Unix.gettimeofday () +. 6.0 in
          let rec wait_exit () =
            match Unix.waitpid [ Unix.WNOHANG ] pid with
            | 0, _ ->
                if Unix.gettimeofday () > exit_deadline then
                  Alcotest.fail
                    "starter/bin/main.exe did not exit cleanly after SIGTERM";
                Eio.Time.sleep clock 0.05;
                wait_exit ()
            | _, Unix.WEXITED code ->
                Alcotest.(check int) "clean exit code 0 after SIGTERM" 0 code
            | _, Unix.WSIGNALED s ->
                Alcotest.fail
                  (Printf.sprintf
                     "process terminated by signal %d instead of clean exit" s)
            | _, Unix.WSTOPPED _ -> Alcotest.fail "process unexpectedly stopped"
          in
          wait_exit ()))

let wrap_dual fn dialect pool =
  Camavel_test.Harness.run_eio @@ fun stdenv ->
  Eio.Switch.run @@ fun sw -> fn ~sw ~stdenv ~pool ~dialect

let () =
  let mdir = migrations_dir () in
  Alcotest.run "test_observability_and_health"
    [
      ( "End_to_end_http_db_worker_correlation_dual_db",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "HTTP X-Request-Id + traceparent through Db.Tx, Jobs.enqueue, \
           Mail.queue, upcasters, Worker, and failed_jobs retry"
          (wrap_dual run_end_to_end_correlation) );
      ( "Metrics_prometheus_and_json_dual_db",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "Lock-free metrics, pool saturation, live queue lag, Prometheus \
           0.0.4, JSON schemaVersion 1, and bearer auth"
          (wrap_dual run_metrics_dual_db) );
      ( "Production_error_ref_and_redaction",
        [
          Alcotest.test_case
            "Production 500 errorRef, strict JSON/HTML rendering, scrubbed \
             NDJSON backtrace, and Cancelled passthrough"
            `Quick test_production_error_ref_and_redaction;
        ] );
      ( "Healthz_liveness_isolation",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "GET/HEAD /healthz fast 200 OK, zero SQL queries, zero Set-Cookie, \
           and survives draining/outage"
          (wrap_dual run_healthz_isolation) );
      ( "Readyz_db_probe_and_outage_dual_db",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "GET /readyz SELECT 1 ping, wedged pool timeout, unreachable DB 503 \
           without credential leaks"
          (wrap_dual run_readyz_dual_db) );
      ( "Readyz_sigterm_draining_transition",
        [
          Alcotest.test_case
            "In-process Shutdown.trigger and real OS SIGTERM flip /readyz to \
             503 draining with Connection: close while /healthz stays 200"
            `Quick test_readyz_sigterm_draining_transition;
        ] );
    ]
