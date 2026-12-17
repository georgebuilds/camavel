(* MIT License. Unit, property, and concurrency tests for Camavel.Telemetry and Camavel_db.Trace_context. *)

module Http = Camavel_http
module Db = Camavel_db
module T = Camavel.Telemetry
module Cfg = Camavel.Config
module Tc = Camavel_db.Trace_context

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

let is_lower_hex_string ~expected_len s =
  String.length s = expected_len
  &&
  let rec loop i all_zero =
    if i >= expected_len then not all_zero
    else
      match s.[i] with
      | '0' -> loop (i + 1) all_zero
      | '1' .. '9' | 'a' .. 'f' -> loop (i + 1) false
      | _ -> false
  in
  loop 0 true

let hex_of_string s =
  let hex_chars = "0123456789abcdef" in
  let len = String.length s in
  let buf = Bytes.create (len * 2) in
  for i = 0 to len - 1 do
    let b = Char.code s.[i] in
    Bytes.set buf (i * 2) hex_chars.[(b lsr 4) land 0x0f];
    Bytes.set buf ((i * 2) + 1) hex_chars.[b land 0x0f]
  done;
  Bytes.to_string buf

let skip_unless_sqlite_returning () =
  if not (Camavel_db.Pool.sqlite_version_supported ()) then (
    Printf.eprintf
      "SKIP: Telemetry SQLite test requires SQLite %s (RETURNING); linked \
       SQLite is %s\n\
       %!"
      Camavel_db.Pool.sqlite_minimum_version
      (Camavel_db.Pool.sqlite_version ());
    Alcotest.skip ())

let with_temp_sqlite_pool ~sw ~stdenv fn =
  skip_unless_sqlite_returning ();
  let path =
    Filename.temp_file
      (Printf.sprintf "camavel_telemetry_%d_" (Unix.getpid ()))
      ".sqlite3"
  in
  Fun.protect
    ~finally:(fun () ->
      List.iter
        (fun p -> try Unix.unlink p with Unix.Unix_error _ -> ())
        [ path; path ^ "-wal"; path ^ "-shm" ])
    (fun () ->
      let uri = Uri.of_string ("sqlite3://" ^ path) in
      let cfg = Db.Pool.default_config ~max_size:4 uri in
      Db.Pool.with_pool ~sw ~clock:stdenv#clock ~stdenv ~config:cfg (fun pool ->
          ignore (Db.Pool.ping pool);
          fn pool))

(* ---- 1. Correlation_and_traceparent ---- *)

let test_correlation_header_validation_and_echo () =
  (* Valid X-Request-Id and W3C v00 traceparent *)
  let tp = "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01" in
  let ctx1 =
    T.Correlation_id.of_incoming_headers
      ~request_id:(Some "  req_abc-123.9:z  ") ~traceparent:(Some tp) ()
  in
  Alcotest.(check string)
    "preserves trimmed valid X-Request-Id" "req_abc-123.9:z" ctx1.correlation_id;
  Alcotest.(check string)
    "preserves W3C trace_id" "4bf92f3577b34da6a3ce929d0e0e4736" ctx1.trace_id;
  Alcotest.(check (option string))
    "preserves W3C parent_id" (Some "00f067aa0ba902b7") ctx1.parent_span_id;
  Alcotest.(check bool)
    "mints fresh 16-hex span_id" true
    (is_lower_hex_string ~expected_len:16 ctx1.span_id
    && not (String.equal ctx1.span_id "00f067aa0ba902b7"));
  Alcotest.(check bool) "preserves sampled bit" true ctx1.sampled;

  (* traceparent alone derives correlation_id from trace_id *)
  let ctx2 =
    T.Correlation_id.of_incoming_headers ~request_id:None
      ~traceparent:
        (Some "00-9a11bc0284f143e8a12209dc8712ef01-71ac9021bb34019e-00") ()
  in
  Alcotest.(check string)
    "traceparent-only correlation_id equals trace_id"
    "9a11bc0284f143e8a12209dc8712ef01" ctx2.correlation_id;
  Alcotest.(check bool) "unsampled flag decoded" false ctx2.sampled;

  (* Valid UUID X-Request-Id derives matching 32-hex trace_id *)
  let ctx3 =
    T.Correlation_id.of_incoming_headers
      ~request_id:(Some "4bf92f35-77b3-4da6-a3ce-929d0e0e4736")
      ~traceparent:None ()
  in
  Alcotest.(check string)
    "UUID request_id preserved" "4bf92f35-77b3-4da6-a3ce-929d0e0e4736"
    ctx3.correlation_id;
  Alcotest.(check string)
    "UUID derives 32-hex trace_id" "4bf92f3577b34da6a3ce929d0e0e4736"
    ctx3.trace_id;

  (* Invalid headers fall back to CSPRNG 32-hex ID *)
  let bad_request_ids =
    [
      "";
      "   ";
      "bad\r\ninjected: 1";
      "bad\nline";
      "bad\x00null";
      "<script>alert(1)</script>";
      "00000000000000000000000000000000";
      "00000000-0000-0000-0000-000000000000";
      String.make 129 'a';
    ]
  in
  List.iter
    (fun bad ->
      let ctx =
        T.Correlation_id.of_incoming_headers ~request_id:(Some bad)
          ~traceparent:None ()
      in
      Alcotest.(check bool)
        ("rejected invalid request_id " ^ String.escaped bad)
        true
        (is_lower_hex_string ~expected_len:32 ctx.correlation_id
        && not (String.equal ctx.correlation_id bad)))
    bad_request_ids;

  let bad_traceparents =
    [
      "";
      "ff-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01";
      "00-00000000000000000000000000000000-00f067aa0ba902b7-01";
      "00-4bf92f3577b34da6a3ce929d0e0e4736-0000000000000000-01";
      "00-4BF92F3577B34DA6A3CE929D0E0E4736-00f067aa0ba902b7-01";
      "00-short-00f067aa0ba902b7-01";
      "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01-extra";
    ]
  in
  List.iter
    (fun bad ->
      Alcotest.(check bool)
        ("parse_traceparent rejects " ^ bad)
        true
        (Option.is_none (Tc.parse_traceparent bad));
      let ctx =
        T.Correlation_id.of_incoming_headers ~request_id:None
          ~traceparent:(Some bad) ()
      in
      Alcotest.(check bool)
        "mints valid fallback trace_id" true
        (is_lower_hex_string ~expected_len:32 ctx.trace_id);
      Alcotest.(check (option string))
        "no parent_span_id on bad traceparent" None ctx.parent_span_id)
    bad_traceparents;

  (* Echo X-Request-Id across every HTTP status class *)
  Eio_main.run @@ fun _stdenv ->
  let mock_clock = Eio_mock.Clock.make () in
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let cfg = Cfg.make_test () in
  let telemetry = T.create ~clock ~config:cfg () in
  let statuses = [ 200; 302; 303; 401; 403; 404; 422; 500; 503 ] in
  List.iter
    (fun status ->
      let mw =
        T.http_middleware telemetry (fun _req -> Http.Response.empty status)
      in
      let cid = Printf.sprintf "req-status-%d" status in
      let req =
        Http.Request.make ~meth:GET
          ~target:(Printf.sprintf "/status/%d" status)
          ~headers:[ ("X-Request-Id", cid) ]
          ()
      in
      let resp = mw req in
      Alcotest.(check int)
        (Printf.sprintf "status %d preserved" status)
        status
        (Http.Response.status resp);
      Alcotest.(check (option string))
        (Printf.sprintf "status %d echoes X-Request-Id" status)
        (Some cid)
        (Http.Response.header resp "X-Request-Id"))
    statuses;

  (* Config observability fields and fingerprint behavior *)
  let base_env =
    [
      ("APP_ENV", "production");
      ("APP_KEY", "0123456789abcdef0123456789abcdef");
      ("DATABASE_URL", "postgresql://app:pw@db.internal:5432/app");
      ("LOG_LEVEL", "debug");
      ("LOG_FORMAT", "pretty");
      ("READYZ_TIMEOUT_SECONDS", "0.75");
      ("METRICS_BEARER_TOKEN", "metrics-token-one-123456");
    ]
  in
  let cfg_prod1 =
    match Cfg.decode (Cfg.Source.of_assoc base_env) with
    | Ok c -> c
    | Error errs -> Alcotest.fail (Cfg.Boot_error.to_human_string errs)
  in
  Alcotest.(check bool)
    "production default readiness grace is 2.0s" true
    (Float.abs (cfg_prod1.shutdown_readiness_grace_s -. 2.0) < 0.001);
  let cfg_prod2 =
    let rotated =
      List.map
        (fun (k, v) ->
          if String.equal k "METRICS_BEARER_TOKEN" then
            (k, "metrics-token-two-987654")
          else (k, v))
        base_env
    in
    match Cfg.decode (Cfg.Source.of_assoc rotated) with
    | Ok c -> c
    | Error errs -> Alcotest.fail (Cfg.Boot_error.to_human_string errs)
  in
  Alcotest.(check string)
    "rotating METRICS_BEARER_TOKEN leaves Config.fingerprint unchanged"
    (Cfg.fingerprint cfg_prod1)
    (Cfg.fingerprint cfg_prod2);
  let cfg_listen_fd =
    match
      Cfg.decode (Cfg.Source.of_assoc (("CAMAVEL_LISTEN_FD", "3") :: base_env))
    with
    | Ok c -> c
    | Error errs -> Alcotest.fail (Cfg.Boot_error.to_human_string errs)
  in
  Alcotest.(check bool)
    "CAMAVEL_LISTEN_FD defaults readiness grace to 0.0s" true
    (Float.abs cfg_listen_fd.shutdown_readiness_grace_s < 0.001)

let test_correlation_and_traceparent_qcheck () =
  let bad_chars =
    [ '\r'; '\n'; '\x00'; '<'; '>'; '"'; '\''; ' '; '\x1b'; ';' ]
  in
  let gen_safe_char =
    QCheck2.Gen.oneof_list [ 'a'; 'z'; 'A'; 'Z'; '0'; '9'; '.'; '_'; ':'; '-' ]
  in
  let gen_case =
    QCheck2.Gen.(
      let* kind = int_range 0 6 in
      let* prefix = string_size ~gen:gen_safe_char (int_range 1 20) in
      let* suffix = string_size ~gen:gen_safe_char (int_range 1 20) in
      let* bad_c = oneof_list bad_chars in
      let* extra_len = int_range 129 180 in
      return (kind, prefix, suffix, bad_c, extra_len))
  in
  let prop =
    QCheck2.Test.make ~count:1000
      ~name:"1000 QCheck2 adversarial X-Request-Id and traceparent trials"
      gen_case (fun (kind, prefix, suffix, bad_c, extra_len) ->
        match kind with
        | 0 ->
            (* Valid request_id preserved *)
            let candidate = "r" ^ prefix ^ suffix in
            let ctx =
              T.Correlation_id.of_incoming_headers ~request_id:(Some candidate)
                ~traceparent:None ()
            in
            String.equal ctx.correlation_id candidate
            && is_lower_hex_string ~expected_len:32 ctx.trace_id
            && is_lower_hex_string ~expected_len:16 ctx.span_id
        | 1 ->
            (* Injection / control char rejected and replaced with 32-hex CSPRNG *)
            let bad = prefix ^ String.make 1 bad_c ^ suffix in
            let ctx =
              T.Correlation_id.of_incoming_headers ~request_id:(Some bad)
                ~traceparent:None ()
            in
            is_lower_hex_string ~expected_len:32 ctx.correlation_id
            && not (String.equal ctx.correlation_id bad)
        | 2 ->
            (* Oversize (>128) rejected *)
            let oversize = String.make extra_len 'x' in
            let ctx =
              T.Correlation_id.of_incoming_headers ~request_id:(Some oversize)
                ~traceparent:None ()
            in
            is_lower_hex_string ~expected_len:32 ctx.correlation_id
        | 3 ->
            (* Version ff traceparent rejected *)
            let bad_tp =
              "ff-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01"
            in
            Option.is_none (Tc.parse_traceparent bad_tp)
        | 4 ->
            (* All-zero trace_id rejected *)
            let bad_tp =
              "00-00000000000000000000000000000000-00f067aa0ba902b7-01"
            in
            Option.is_none (Tc.parse_traceparent bad_tp)
        | 5 ->
            (* All-zero parent_id rejected *)
            let bad_tp =
              "00-4bf92f3577b34da6a3ce929d0e0e4736-0000000000000000-01"
            in
            Option.is_none (Tc.parse_traceparent bad_tp)
        | _ ->
            (* All-zero request_id rejected *)
            let zeros = String.make (1 + (extra_len mod 32)) '0' in
            let ctx =
              T.Correlation_id.of_incoming_headers ~request_id:(Some zeros)
                ~traceparent:None ()
            in
            is_lower_hex_string ~expected_len:32 ctx.correlation_id
            && not (String.equal ctx.correlation_id zeros))
  in
  QCheck2.Test.check_exn prop

(* ---- 2. Concurrent_fiber_isolation ---- *)

let test_50_concurrent_fibers_isolated () =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  with_temp_sqlite_pool ~sw ~stdenv (fun pool ->
      let clock = (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t) in
      let cfg = Cfg.make_test () in
      let telemetry = T.create ~clock ~config:cfg () in
      let db_spans_mu = Mutex.create () in
      let db_spans : T.Hooks.db_span list ref = ref [] in
      T.set_hooks telemetry
        {
          T.Hooks.noop with
          on_db_query =
            (fun sp ->
              Mutex.lock db_spans_mu;
              Fun.protect
                ~finally:(fun () -> Mutex.unlock db_spans_mu)
                (fun () -> db_spans := sp :: !db_spans));
        };
      T.install_process_hooks telemetry;
      Fun.protect
        ~finally:(fun () ->
          Db.Observer.set_telemetry_hook None;
          Db.Jobs.set_enqueue_hook None)
        (fun () ->
          let select_one =
            Caqti_request.Infix.(
              (Caqti_type.string ->! Caqti_type.string) @@ "SELECT ?")
          in
          let leaks = Atomic.make 0 in
          let handler =
            T.http_middleware telemetry (fun req ->
                let expected_cid =
                  Option.get (Http.Request.header req "X-Request-Id")
                in
                let expected_tid =
                  Option.get (Http.Request.query_param req "tid")
                in
                let check_current () =
                  match T.Correlation_id.current_trace_context () with
                  | Some ctx
                    when String.equal ctx.correlation_id expected_cid
                         && String.equal ctx.trace_id expected_tid ->
                      ()
                  | _ -> Atomic.incr leaks
                in
                check_current ();
                Eio.Fiber.yield ();
                Eio.Time.sleep clock 0.002;
                check_current ();
                let db_res =
                  Db.Tx.transaction ~sqlite_mode:`Deferred pool (fun tx ->
                      check_current ();
                      let echoed =
                        Db.Query.find
                          ~name:("fiber_query_" ^ expected_cid)
                          tx select_one expected_cid
                      in
                      Eio.Fiber.yield ();
                      check_current ();
                      Ok echoed)
                in
                (match db_res with
                | Ok echoed when String.equal echoed expected_cid -> ()
                | _ -> Atomic.incr leaks);
                Eio.Time.sleep clock 0.002;
                check_current ();
                Http.Response.text Http.Status.ok expected_cid)
          in
          let promises =
            List.init 50 (fun idx ->
                let p, u = Eio.Promise.create () in
                Eio.Fiber.fork ~sw (fun () ->
                    let cid = Printf.sprintf "fiber-corr-%03d" idx in
                    let tid =
                      Printf.sprintf "0000000000000000000000000000%04x" (idx + 1)
                    in
                    let tp = Printf.sprintf "00-%s-0000000000000001-01" tid in
                    let req =
                      Http.Request.make ~meth:GET
                        ~target:(Printf.sprintf "/work?tid=%s" tid)
                        ~headers:[ ("X-Request-Id", cid); ("traceparent", tp) ]
                        ()
                    in
                    let resp = handler req in
                    Eio.Promise.resolve u (cid, tid, resp));
                p)
          in
          List.iter
            (fun p ->
              let cid, _tid, resp = Eio.Promise.await p in
              Alcotest.(check int)
                "fiber status 200" 200
                (Http.Response.status resp);
              Alcotest.(check (option string))
                "fiber X-Request-Id matches" (Some cid)
                (Http.Response.header resp "X-Request-Id");
              Alcotest.(check string)
                "fiber body matches" cid
                (Http.Response.body_string resp))
            promises;
          Alcotest.(check int)
            "zero cross-fiber trace leaks across 50 fibers" 0 (Atomic.get leaks);
          Alcotest.(check bool)
            "captured at least 50 db_spans" true
            (List.length !db_spans >= 50);
          List.iter
            (fun (sp : T.Hooks.db_span) ->
              if String.starts_with ~prefix:"fiber_query_" sp.query_name then
                let expected =
                  String.sub sp.query_name 12 (String.length sp.query_name - 12)
                in
                Alcotest.(check string)
                  "db_span correlation_id matches query fiber" expected
                  sp.correlation_id)
            !db_spans))

(* ---- 3. Json_logs_reporter_schema ---- *)

let test_json_logs_reporter_schema () =
  Eio_main.run @@ fun _stdenv ->
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_765_027_204.112;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let cfg = Cfg.make_test () in
  let redactor = T.Redactor.create cfg in
  let lines : string list ref = ref [] in
  let prev_reporter = Logs.reporter () in
  let prev_level = Logs.level () in
  Fun.protect
    ~finally:(fun () ->
      Logs.set_reporter prev_reporter;
      Logs.set_level prev_level)
    (fun () ->
      let reporter =
        T.Log.make_json_reporter ~clock ~redactor
          ~output:(fun l -> lines := l :: !lines)
          ()
      in
      Logs.set_reporter reporter;
      Logs.set_level (Some Logs.Debug);
      let ctx : Tc.t =
        {
          correlation_id = "corr-json-001";
          trace_id = "4bf92f3577b34da6a3ce929d0e0e4736";
          span_id = "00f067aa0ba902b7";
          parent_span_id = None;
          sampled = true;
        }
      in
      T.Correlation_id.with_trace_context ctx (fun () ->
          T.Log.info ~component:"http.server" ~event:"http.request.completed"
            ~duration_ms:6.41
            ~fields:
              [
                ("method", `String "POST");
                ("authorization", `String "Bearer secret_jwt_value");
              ]
            "POST /posts\nline2\r\nline3";
          T.Log.error ~component:"http.error_boundary"
            ~event:"http.unhandled_exception"
            ~error_ref:"err_0123456789abcdef0123456789abcdef"
            ~fields:[ ("status", `Int 500) ]
            "Unhandled error";
          Logs.info (fun m -> m "Standard Logs.info line\nwith newline");
          Logs.warn (fun m -> m "Standard Logs.warn message");
          Logs.err (fun m -> m "Standard Logs.err message"));
      let emitted = List.rev !lines in
      Alcotest.(check int) "5 NDJSON lines emitted" 5 (List.length emitted);
      let required_keys =
        [
          "timestamp";
          "level";
          "correlationId";
          "traceId";
          "spanId";
          "component";
          "event";
          "message";
          "durationMs";
          "fields";
        ]
      in
      List.iter
        (fun line ->
          Alcotest.(check bool)
            "single line without raw LF or CR" false
            (String.contains line '\n' || String.contains line '\r');
          let json = Yojson.Safe.from_string line in
          let keys = Yojson.Safe.Util.keys json in
          List.iter
            (fun k ->
              Alcotest.(check bool)
                ("JSON log contains key " ^ k)
                true (List.mem k keys))
            required_keys;
          Alcotest.(check string)
            "correlationId bound" "corr-json-001"
            Yojson.Safe.Util.(member "correlationId" json |> to_string);
          Alcotest.(check string)
            "traceId bound" "4bf92f3577b34da6a3ce929d0e0e4736"
            Yojson.Safe.Util.(member "traceId" json |> to_string);
          Alcotest.(check string)
            "spanId bound" "00f067aa0ba902b7"
            Yojson.Safe.Util.(member "spanId" json |> to_string))
        emitted;
      let first = Yojson.Safe.from_string (List.nth emitted 0) in
      Alcotest.(check string)
        "fields authorization redacted" "<REDACTED>"
        Yojson.Safe.Util.(
          member "fields" first |> member "authorization" |> to_string);
      let second = Yojson.Safe.from_string (List.nth emitted 1) in
      Alcotest.(check string)
        "errorRef emitted on error log" "err_0123456789abcdef0123456789abcdef"
        Yojson.Safe.Util.(member "errorRef" second |> to_string))

let test_pretty_logs_reporter () =
  Eio_main.run @@ fun _stdenv ->
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_765_027_204.112;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let cfg = Cfg.make_test () in
  let redactor = T.Redactor.create cfg in
  let lines : string list ref = ref [] in
  let prev_reporter = Logs.reporter () in
  let prev_level = Logs.level () in
  Fun.protect
    ~finally:(fun () ->
      Logs.set_reporter prev_reporter;
      Logs.set_level prev_level)
    (fun () ->
      T.Log.install ~clock ~redactor ~format:T.Log.Pretty ~level:Logs.Info
        ~output:(fun l -> lines := l :: !lines)
        ();
      let cid = T.Correlation_id.generate () in
      T.Correlation_id.with_correlation_id cid (fun () ->
          T.Log.info ~component:"http.server" ~event:"http.request"
            "handled password=supersecretvalue";
          T.Log.error ~component:"http.error_boundary"
            ~event:"http.unhandled_exception" ~error_ref:"err_pretty_001"
            "unhandled");
      let emitted = List.rev !lines in
      Alcotest.(check int) "two pretty lines" 2 (List.length emitted);
      let first = List.nth emitted 0 in
      Alcotest.(check bool)
        "pretty line has INFO" true
        (let rec has sub s i =
           if i + String.length sub > String.length s then false
           else if String.sub s i (String.length sub) = sub then true
           else has sub s (i + 1)
         in
         has "INFO" first 0);
      Alcotest.(check bool)
        "pretty line has correlation id" true
        (let rec has sub s i =
           if i + String.length sub > String.length s then false
           else if String.sub s i (String.length sub) = sub then true
           else has sub s (i + 1)
         in
         has ("corr=" ^ T.Correlation_id.to_string cid) first 0);
      Alcotest.(check bool)
        "pretty line has component and event" true
        (let rec has sub s i =
           if i + String.length sub > String.length s then false
           else if String.sub s i (String.length sub) = sub then true
           else has sub s (i + 1)
         in
         has "http.server/http.request" first 0);
      Alcotest.(check bool)
        "pretty line scrubs secret" false
        (let rec has sub s i =
           if i + String.length sub > String.length s then false
           else if String.sub s i (String.length sub) = sub then true
           else has sub s (i + 1)
         in
         has "supersecretvalue" first 0);
      let second = List.nth emitted 1 in
      Alcotest.(check bool)
        "pretty line includes errorRef" true
        (let rec has sub s i =
           if i + String.length sub > String.length s then false
           else if String.sub s i (String.length sub) = sub then true
           else has sub s (i + 1)
         in
         has "errorRef=err_pretty_001" second 0))

(* ---- 4. Recursive_redaction_qcheck ---- *)
(* ---- 4. Recursive_redaction_qcheck ---- *)

let test_recursive_redaction_qcheck () =
  let raw_app_key = "A8xK2mP9vL4nQ7tW1zB5cF3hJ6yD0sRe" in
  let b64_app_key = Base64.encode_string raw_app_key in
  let b64url_app_key =
    Base64.encode_string ~alphabet:Base64.uri_safe_alphabet ~pad:false
      raw_app_key
  in
  let hex_lo_key = hex_of_string raw_app_key in
  let hex_hi_key = String.uppercase_ascii hex_lo_key in
  let db_pw = "SuperDbSecretPass_2026!" in
  let db_url =
    Printf.sprintf
      "postgresql://svc_app:%s@db.internal:5432/prod?token=qtok9988" db_pw
  in
  let metrics_tok =
    Result.get_ok
      (Camavel.Secret.of_nonempty_token "metrics_bearer_secret_445566")
  in
  let extra_tok =
    Result.get_ok (Camavel.Secret.of_nonempty_token "stripe_sk_live_1122334455")
  in
  let cfg =
    Cfg.make_test ~app_env:Cfg.App_env.Production ~app_key_raw:raw_app_key
      ~database_url:db_url ~metrics_bearer_token:metrics_tok ()
  in
  let redactor =
    T.Redactor.create ~extra_secrets:[ ("stripe", extra_tok) ] cfg
  in

  (* Explicit sensitive header & key checks *)
  let sensitive_keys =
    [
      "Authorization";
      "Proxy-Authorization";
      "Cookie";
      "Set-Cookie";
      "X-CSRF-Token";
      "X-XSRF-Token";
      "X-Api-Key";
      "password";
      "user_password";
      "userPassword";
      "client_secret";
      "accessToken";
      "api_key";
      "apikey";
      "private_key";
      "database_url";
    ]
  in
  List.iter
    (fun k ->
      Alcotest.(check bool)
        ("is_sensitive_key " ^ k) true
        (T.Redactor.is_sensitive_key k))
    sensitive_keys;

  let benign_keys =
    [
      "correlationId";
      "traceId";
      "spanId";
      "errorRef";
      "method";
      "path";
      "status";
      "title";
      "username";
      "email";
      "bypass";
    ]
  in
  List.iter
    (fun k ->
      Alcotest.(check bool)
        ("benign key not flagged: " ^ k)
        false
        (T.Redactor.is_sensitive_key k))
    benign_keys;

  (* 1,000 QCheck2 trials over nested JSON objects, arrays, and strings *)
  let gen_word =
    QCheck2.Gen.(string_size ~gen:(char_range 'a' 'z') (int_range 3 16))
  in
  let gen_case =
    QCheck2.Gen.(
      let* benign_val = gen_word in
      let* secret_val = gen_word in
      let* sensitive_key = oneof_list sensitive_keys in
      let* variant = int_range 0 7 in
      return (benign_val, "val_" ^ secret_val ^ "_999", sensitive_key, variant))
  in
  let prop =
    QCheck2.Test.make ~count:1000
      ~name:"1000 QCheck2 recursive JSON and literal redaction trials" gen_case
      (fun (benign_val, secret_val, sensitive_key, variant) ->
        let embedded_secret, forbidden =
          match variant with
          | 0 -> (raw_app_key, raw_app_key)
          | 1 -> (b64_app_key, b64_app_key)
          | 2 -> (b64url_app_key, b64url_app_key)
          | 3 -> (hex_lo_key, hex_lo_key)
          | 4 -> (hex_hi_key, hex_hi_key)
          | 5 -> (db_url, db_pw)
          | 6 -> ("metrics_bearer_secret_445566", "metrics_bearer_secret_445566")
          | _ -> ("stripe_sk_live_1122334455", "stripe_sk_live_1122334455")
        in
        let input : Yojson.Safe.t =
          `Assoc
            [
              ("benign", `String benign_val);
              (sensitive_key, `String secret_val);
              ( "nested",
                `Assoc
                  [
                    ("keep", `String ("ok_" ^ benign_val));
                    ( "items",
                      `List
                        [
                          `Assoc [ (sensitive_key, `String secret_val) ];
                          `String ("msg=" ^ embedded_secret);
                          `String
                            ("Authorization: Bearer " ^ secret_val
                           ^ "\nCookie: s=" ^ secret_val);
                        ] );
                  ] );
            ]
        in
        let scrubbed = T.Redactor.scrub_yojson redactor input in
        let serialized = Yojson.Safe.to_string scrubbed in
        let benign_preserved =
          String.equal
            Yojson.Safe.Util.(member "benign" scrubbed |> to_string)
            benign_val
          && String.equal
               Yojson.Safe.Util.(
                 member "nested" scrubbed |> member "keep" |> to_string)
               ("ok_" ^ benign_val)
        in
        let top_redacted =
          String.equal
            Yojson.Safe.Util.(member sensitive_key scrubbed |> to_string)
            "<REDACTED>"
        in
        let no_secret_leak =
          (not (contains_substring ~haystack:serialized ~needle:secret_val))
          && not (contains_substring ~haystack:serialized ~needle:forbidden)
        in
        benign_preserved && top_redacted && no_secret_leak)
  in
  QCheck2.Test.check_exn prop

(* ---- 5. W3c_span_hooks_hierarchy ---- *)

let test_w3c_span_hooks_hierarchy_and_isolation () =
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  with_temp_sqlite_pool ~sw ~stdenv (fun pool ->
      let clock = (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t) in
      let cfg = Cfg.make_test () in
      let telemetry = T.create ~clock ~config:cfg () in
      let http_spans : T.Hooks.http_span list ref = ref [] in
      let db_spans : T.Hooks.db_span list ref = ref [] in
      let job_spans : T.Hooks.job_span list ref = ref [] in
      let throwing_hook : T.Hooks.t =
        {
          on_http_request = (fun _ -> failwith "broken http exporter");
          on_db_query = (fun _ -> failwith "broken db exporter");
          on_job_lifecycle = (fun _ -> failwith "broken job exporter");
        }
      in
      let recording_hook : T.Hooks.t =
        {
          on_http_request = (fun sp -> http_spans := sp :: !http_spans);
          on_db_query = (fun sp -> db_spans := sp :: !db_spans);
          on_job_lifecycle = (fun sp -> job_spans := sp :: !job_spans);
        }
      in
      T.set_hooks telemetry throwing_hook;
      T.add_hooks telemetry recording_hook;
      T.install_process_hooks telemetry;
      Fun.protect
        ~finally:(fun () ->
          Db.Observer.set_telemetry_hook None;
          Db.Jobs.set_enqueue_hook None)
        (fun () ->
          (* Create minimal jobs table in temp SQLite for enqueue test *)
          let create_jobs_req =
            Caqti_request.Infix.(
              (Caqti_type.unit ->. Caqti_type.unit)
              @@ "CREATE TABLE jobs (id INTEGER PRIMARY KEY AUTOINCREMENT, \
                  queue TEXT NOT NULL, job_name TEXT NOT NULL, payload_version \
                  INTEGER NOT NULL, payload TEXT NOT NULL, attempts INTEGER \
                  NOT NULL DEFAULT 0, max_attempts INTEGER NOT NULL DEFAULT 5, \
                  available_at TEXT NOT NULL, leased_until TEXT, leased_by \
                  TEXT, created_at TEXT NOT NULL DEFAULT \
                  (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')))")
          in
          Db.Query.On_pool.exec ~name:"test.create_jobs" pool create_jobs_req ();
          db_spans := [];
          let job_spec =
            Db.Jobs.make_spec ~name:"test.span_job"
              ~contract:Camavel_shared.Contract.string
              ~encode_json:(fun s -> `Assoc [ ("msg", `String s) ])
              ~decode_json:(function
                | `Assoc [ ("msg", `String s) ] -> Ok s
                | _ -> Error "expected single-key object")
              ~handler:(fun _pool _payload -> Ok ())
              ()
          in
          let handler =
            T.http_middleware telemetry (fun _req ->
                let _ =
                  Db.Tx.transaction pool (fun tx ->
                      ignore (Db.Jobs.enqueue tx job_spec "hello-span");
                      Ok ())
                in
                Http.Response.text Http.Status.ok "enqueued")
          in
          let incoming_tp =
            "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01"
          in
          let req =
            Http.Request.make ~meth:POST ~target:"/enqueue"
              ~headers:
                [
                  ("X-Request-Id", "req-span-01"); ("traceparent", incoming_tp);
                ]
              ()
          in
          let resp = handler req in
          Alcotest.(check int)
            "request succeeds despite throwing hook" 200
            (Http.Response.status resp);
          Alcotest.(check int)
            "1 http_span recorded" 1 (List.length !http_spans);
          let hsp = List.hd !http_spans in
          Alcotest.(check string)
            "http_span trace_id" "4bf92f3577b34da6a3ce929d0e0e4736" hsp.trace_id;
          Alcotest.(check (option string))
            "http_span parent_span_id" (Some "00f067aa0ba902b7")
            hsp.parent_span_id;
          Alcotest.(check bool)
            "http_span span_id is valid 16-hex" true
            (is_lower_hex_string ~expected_len:16 hsp.span_id);
          Alcotest.(check bool)
            "at least 1 db_span recorded" true
            (List.length !db_spans >= 1);
          List.iter
            (fun (dsp : T.Hooks.db_span) ->
              Alcotest.(check (option string))
                "db_span trace_id matches HTTP span" (Some hsp.trace_id)
                dsp.trace_id;
              Alcotest.(check (option string))
                "db_span parent_span_id links to HTTP span_id"
                (Some hsp.span_id) dsp.parent_span_id;
              Alcotest.(check bool)
                "db_span has 16-hex span_id" true
                (is_lower_hex_string ~expected_len:16 dsp.span_id))
            !db_spans;

          (* Run claimed job through Worker with telemetry around_handler & on_job_event *)
          let reg = Db.Jobs.Registry.create () in
          Db.Jobs.Registry.register reg job_spec;
          let wcfg =
            Db.Worker.default_config ~queues:[ "default" ] ~concurrency:1
              ~once:true
              ~around_handler:(T.worker_around_handler telemetry)
              ~on_job_event:(T.worker_on_job_event telemetry)
              Db.Dialect.Sqlite
          in
          let summary =
            Db.Worker.run ~sw ~clock ~pool ~registry:reg ~config:wcfg ()
          in
          Alcotest.(check int) "worker succeeded 1 job" 1 summary.succeeded;
          let stages =
            List.rev !job_spans
            |> List.map (fun (s : T.Hooks.job_span) -> s.stage)
          in
          Alcotest.(check bool)
            "job_spans contain Enqueued, Claimed, and Succeeded" true
            (List.mem T.Hooks.Enqueued stages
            && List.mem T.Hooks.Claimed stages
            && List.mem T.Hooks.Succeeded stages);
          List.iter
            (fun (jsp : T.Hooks.job_span) ->
              Alcotest.(check string)
                "job_span trace_id matches HTTP trace_id" hsp.trace_id
                jsp.trace_id;
              Alcotest.(check string)
                "job_span correlation_id matches HTTP" "req-span-01"
                jsp.correlation_id;
              Alcotest.(check (option string))
                "job_span parent_span_id links to HTTP span_id"
                (Some hsp.span_id) jsp.parent_span_id;
              Alcotest.(check bool)
                "job_span span_id is valid 16-hex" true
                (is_lower_hex_string ~expected_len:16 jsp.span_id))
            !job_spans))

let test_ssr_fallback_ndjson_telemetry () =
  Eio_main.run @@ fun stdenv ->
  let clock = stdenv#clock in
  let cfg = Camavel.Config.make_test () in
  let redactor = T.Redactor.create cfg in
  let lines = ref [] in
  let reporter =
    T.Log.make_json_reporter ~clock ~redactor
      ~output:(fun line -> lines := line :: !lines)
      ()
  in
  let prev = Logs.reporter () in
  let prev_lvl = Logs.level () in
  Fun.protect
    ~finally:(fun () ->
      Logs.set_reporter prev;
      Logs.set_level prev_lvl)
    (fun () ->
      Logs.set_reporter reporter;
      Logs.set_level (Some Logs.Warning);
      let cid =
        Result.get_ok (T.Correlation_id.of_header "req-ssr-fallback-01")
      in
      let ssr_cfg =
        Camavel_inertia.Ssr.make_with_dispatcher ~clock ~timeout_ms:50
          ~on_fallback:(fun ev ->
            T.Log.warn ~component:"camavel_inertia.ssr" ~event:"ssr.fallback"
              ~duration_ms:ev.duration_ms
              ~fields:
                [
                  ( "reason",
                    `String (Camavel_inertia.Ssr.reason_to_string ev.reason) );
                  ("component", `String ev.component);
                  ("url", `String ev.url);
                ]
              "Inertia SSR sidecar fallback to client-side rendering")
          (fun _page -> Ok (500, "sidecar boom"))
      in
      T.Correlation_id.with_correlation_id cid (fun () ->
          let outcome =
            Camavel_inertia.Ssr.render ssr_cfg ~app_id:"app"
              ~component:"Posts/Index" ~url:"/posts"
              (`Assoc
                 [
                   ("component", `String "Posts/Index");
                   ( "props",
                     `Assoc
                       [ ("secretProp", `String "TOP_SECRET_PROP_VALUE_999") ]
                   );
                 ])
          in
          Alcotest.(check bool)
            "SSR returned Fallback" true
            (match outcome with
            | Camavel_inertia.Ssr.Fallback _ -> true
            | _ -> false));
      match !lines with
      | [ raw_line ] ->
          let j = Yojson.Safe.from_string (String.trim raw_line) in
          Alcotest.(check string)
            "NDJSON correlationId matches" "req-ssr-fallback-01"
            Yojson.Safe.Util.(member "correlationId" j |> to_string);
          Alcotest.(check string)
            "NDJSON event is ssr.fallback" "ssr.fallback"
            Yojson.Safe.Util.(member "event" j |> to_string);
          Alcotest.(check bool)
            "NDJSON does not leak page props" false
            (let rec has i =
               let sub = "TOP_SECRET_PROP_VALUE_999" in
               if i + String.length sub > String.length raw_line then false
               else if String.sub raw_line i (String.length sub) = sub then true
               else has (i + 1)
             in
             has 0)
      | other ->
          Alcotest.failf "Expected 1 NDJSON warning line, got %d"
            (List.length other))

let test_correlation_ids_and_redaction_units () =
  let module T = Camavel.Telemetry in
  let is_hex c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') in
  Eio_main.run @@ fun _stdenv ->
  let uuid =
    T.Correlation_id.generate_uuid_v4 () |> T.Correlation_id.to_string
  in
  Alcotest.(check int) "uuid length" 36 (String.length uuid);
  Alcotest.(check char) "uuid version" '4' uuid.[14];
  Alcotest.(check bool)
    "uuid variant" true
    (List.mem uuid.[19] [ '8'; '9'; 'a'; 'b' ]);
  Alcotest.(check bool)
    "uuid hex" true
    (String.for_all (fun c -> c = '-' || is_hex c) uuid);
  let span = T.Correlation_id.new_span_id () in
  Alcotest.(check int) "span length" 16 (String.length span);
  Alcotest.(check bool) "span hex" true (String.for_all is_hex span);
  Alcotest.(check string)
    "sentinel outside" "none"
    (T.Correlation_id.current_or_sentinel ());
  let cid = T.Correlation_id.generate () in
  T.Correlation_id.with_correlation_id cid (fun () ->
      Alcotest.(check string)
        "current sentinel"
        (T.Correlation_id.to_string cid)
        (T.Correlation_id.current_or_sentinel ()));
  Alcotest.(check string)
    "sentinel restored" "none"
    (T.Correlation_id.current_or_sentinel ());
  (try T.Correlation_id.with_correlation_id cid (fun () -> failwith "boom")
   with Failure _ -> ());
  Alcotest.(check string)
    "sentinel after exception" "none"
    (T.Correlation_id.current_or_sentinel ());
  let cfg =
    Camavel.Config.make_test ~app_env:Camavel.Config.App_env.Test
      ~app_key_raw:"0123456789abcdef0123456789abcdef" ()
  in
  let redactor = T.Redactor.create cfg in
  let json =
    `Assoc
      [
        ("password", `String "secret-value");
        ("safe", `String "visible");
        ("nested", `List [ `Assoc [ ("api_key", `String "k") ] ]);
        ("token", `Int 1);
        ("null", `Null);
      ]
  in
  let scrubbed = T.Redactor.scrub_yojson redactor json in
  let open Yojson.Safe.Util in
  Alcotest.(check string)
    "password redacted" "<REDACTED>"
    (scrubbed |> member "password" |> to_string);
  Alcotest.(check string)
    "safe preserved" "visible"
    (scrubbed |> member "safe" |> to_string);
  Alcotest.(check string)
    "nested api key redacted" "<REDACTED>"
    (scrubbed |> member "nested" |> index 0 |> member "api_key" |> to_string);
  Alcotest.(check string)
    "token redacted" "<REDACTED>"
    (scrubbed |> member "token" |> to_string);
  let headers =
    T.Redactor.scrub_headers redactor
      [ ("Authorization", "Bearer x"); ("X-Safe", "visible") ]
  in
  Alcotest.(check (option string))
    "authorization header redacted" (Some "<REDACTED>")
    (List.assoc_opt "Authorization" headers);
  Alcotest.(check (option string))
    "safe header preserved" (Some "visible")
    (List.assoc_opt "X-Safe" headers)

let test_redactor_pattern_amendment () =
  let cfg = Cfg.make_test () in
  let token = "cmv_pat_" ^ String.make 61 'A' in
  let redactor =
    T.Redactor.add_pattern (T.Redactor.create cfg) "cmv_pat_[0-9A-Za-z]{61}"
  in
  let free_text = "request failed for " ^ token ^ " at line 4" in
  let scrubbed = T.Redactor.scrub_string redactor free_text in
  Alcotest.(check bool)
    "free text no longer contains the token" false
    (contains_substring ~haystack:scrubbed ~needle:token);
  Alcotest.(check bool)
    "free text keeps the replacement" true
    (contains_substring ~haystack:scrubbed ~needle:"<REDACTED>");
  let exception_text =
    Printexc.to_string (Failure ("boom " ^ token))
    |> T.Redactor.scrub_string redactor
  in
  Alcotest.(check bool)
    "exception message no longer contains the token" false
    (contains_substring ~haystack:exception_text ~needle:token);
  let json =
    T.Redactor.scrub_yojson redactor
      (`Assoc [ ("message", `String ("token=" ^ token)) ])
  in
  let rendered = Yojson.Safe.to_string json in
  Alcotest.(check bool)
    "JSON string no longer contains the token" false
    (contains_substring ~haystack:rendered ~needle:token);
  Alcotest.(check bool)
    "JSON string keeps the replacement" true
    (contains_substring ~haystack:rendered ~needle:"<REDACTED>");
  Alcotest.(check bool)
    "invalid pattern is rejected" true
    (match T.Redactor.add_pattern redactor "(" with
    | _ -> false
    | exception Invalid_argument _ -> true)

let () =
  Alcotest.run "test_telemetry"
    [
      ( "Correlation_ids_and_redaction_units",
        [
          Alcotest.test_case "UUID/span IDs, fiber correlation, and redaction"
            `Quick test_correlation_ids_and_redaction_units;
        ] );
      ( "Correlation_and_traceparent",
        [
          Alcotest.test_case
            "X-Request-Id, W3C traceparent, HTTP status echo, and Config \
             observability"
            `Quick test_correlation_header_validation_and_echo;
          Alcotest.test_case
            "QCheck2 1,000 adversarial header validation trials" `Quick
            test_correlation_and_traceparent_qcheck;
        ] );
      ( "Concurrent_fiber_isolation",
        [
          Alcotest.test_case
            "50 interleaved concurrent fibers keep isolated trace context \
             across Db.Tx"
            `Quick test_50_concurrent_fibers_isolated;
        ] );
      ( "Json_logs_reporter_schema",
        [
          Alcotest.test_case
            "Single-line NDJSON schema for Telemetry.Log and Logs.*" `Quick
            test_json_logs_reporter_schema;
          Alcotest.test_case "Pretty reporter scrubbing and correlation" `Quick
            test_pretty_logs_reporter;
          Alcotest.test_case
            "SSR fallback NDJSON warning carries correlationId and zero leaked \
             props"
            `Quick test_ssr_fallback_ndjson_telemetry;
        ] );
      ( "Recursive_redaction_qcheck",
        [
          Alcotest.test_case
            "1,000 QCheck2 recursive JSON, header, Secret.t, and Database_url \
             redaction trials"
            `Quick test_recursive_redaction_qcheck;
        ] );
      ( "W3c_span_hooks_hierarchy",
        [
          Alcotest.test_case
            "Zero-lock W3C span parent-child hierarchy and user hook exception \
             isolation"
            `Quick test_w3c_span_hooks_hierarchy_and_isolation;
        ] );
      ( "Redactor_pattern",
        [
          Alcotest.test_case
            "registered regular expressions scrub free text, exceptions, and \
             JSON strings"
            `Quick test_redactor_pattern_amendment;
        ] );
    ]
