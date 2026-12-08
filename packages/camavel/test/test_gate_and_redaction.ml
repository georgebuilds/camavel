(* MIT License. Tests for Camavel.Gate, Config security keys, and Camavel.Error_boundary production 500 redaction. *)

module Http = Camavel_http
module Gate = Camavel.Gate
module Eb = Camavel.Error_boundary
module Cfg = Camavel.Config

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

(* ---- 1. Gate & Config security settings ---- *)

let test_gate_combinators_and_responses () =
  Alcotest.(check bool) "allow is_allowed" true (Gate.is_allowed Gate.allow);
  Alcotest.(check bool) "allow not is_denied" false (Gate.is_denied Gate.allow);
  Alcotest.(check bool) "deny is_denied" true (Gate.is_denied (Gate.deny "no"));

  (* Empty/whitespace deny normalizes to default reason *)
  (match Gate.deny "   " with
  | Gate.Deny r ->
      Alcotest.(check string)
        "normalized default reason" "This action is unauthorized." r
  | Gate.Allow -> Alcotest.fail "Expected Deny");

  Alcotest.(check bool)
    "allow_if true" true
    (Gate.equal_decision Gate.Allow (Gate.allow_if true ~reason:"nope"));
  Alcotest.(check bool)
    "allow_if false" true
    (Gate.equal_decision (Gate.Deny "nope")
       (Gate.allow_if false ~reason:"nope"));
  Alcotest.(check bool)
    "deny_if true" true
    (Gate.equal_decision (Gate.Deny "blocked")
       (Gate.deny_if true ~reason:"blocked"));
  Alcotest.(check bool)
    "deny_if false" true
    (Gate.equal_decision Gate.Allow (Gate.deny_if false ~reason:"blocked"));

  (* all evaluates left-to-right *)
  Alcotest.(check bool)
    "all empty -> Allow" true
    (Gate.equal_decision Gate.Allow (Gate.all []));
  Alcotest.(check bool)
    "all returns first Deny" true
    (Gate.equal_decision (Gate.Deny "first")
       (Gate.all [ Gate.allow; Gate.deny "first"; Gate.deny "second" ]));

  (* any returns Allow if any Allow, first Deny otherwise, or fallback on empty *)
  Alcotest.(check bool)
    "any with Allow -> Allow" true
    (Gate.equal_decision Gate.Allow
       (Gate.any ~reason:"fallback" [ Gate.deny "no"; Gate.allow ]));
  Alcotest.(check bool)
    "any all Deny -> first Deny" true
    (Gate.equal_decision (Gate.Deny "first")
       (Gate.any ~reason:"fallback" [ Gate.deny "first"; Gate.deny "second" ]));
  Alcotest.(check bool)
    "any empty -> fallback" true
    (Gate.equal_decision (Gate.Deny "fallback")
       (Gate.any ~reason:"fallback" []));

  (* authorize / authorize_exn *)
  Alcotest.(check bool)
    "authorize Allow" true
    (Gate.authorize Gate.allow = Ok ());
  (match Gate.authorize (Gate.deny "Owner only.") with
  | Error err ->
      Alcotest.(check string)
        "Error.reason" "Owner only." (Gate.Error.reason err)
  | Ok () -> Alcotest.fail "Expected Error");
  Gate.authorize_exn Gate.allow;
  let raised =
    try
      Gate.authorize_exn (Gate.deny "Denied!");
      false
    with Gate.Forbidden err -> String.equal (Gate.Error.reason err) "Denied!"
  in
  Alcotest.(check bool) "authorize_exn raises Forbidden" true raised;

  (* to_response across API JSON, Inertia HTML, and browser HTML *)
  let err = Gate.Error.make "Only <author> can edit." in
  let r_api =
    Gate.to_response
      (Http.Request.make ~meth:PATCH ~target:"/api/posts/1" ())
      err
  in
  Alcotest.(check int) "API 403" 403 (Http.Response.status r_api);
  Alcotest.(check (option string))
    "API 403 Cache-Control" (Some "no-store, private")
    (Http.Response.header r_api "Cache-Control");
  let j_api = Yojson.Safe.from_string (Http.Response.body_string r_api) in
  Alcotest.(check string)
    "API 403 code" "forbidden"
    Yojson.Safe.Util.(member "error" j_api |> to_string);
  Alcotest.(check string)
    "API 403 message" "Only <author> can edit."
    Yojson.Safe.Util.(member "message" j_api |> to_string);

  let r_web =
    Gate.to_response
      (Http.Request.make ~meth:GET ~target:"/posts/1/edit"
         ~headers:[ ("X-Inertia", "true"); ("Accept", "application/json") ]
         ())
      err
  in
  Alcotest.(check int) "Web/Inertia 403" 403 (Http.Response.status r_web);
  Alcotest.(check (option string))
    "Web/Inertia 403 Vary" (Some "X-Inertia")
    (Http.Response.header r_web "Vary");
  let html_body = Http.Response.body_string r_web in
  Alcotest.(check bool)
    "HTML escaped angle brackets" true
    (contains_substring ~haystack:html_body
       ~needle:"Only &lt;author&gt; can edit."
    && not (contains_substring ~haystack:html_body ~needle:"<author>"))

let test_config_security_keys_and_fingerprint () =
  let base_env =
    [
      ("APP_ENV", "production");
      ("APP_KEY", "0123456789abcdef0123456789abcdef");
      ("DATABASE_URL", "postgresql://app:secret@db.internal:5432/camavel");
      ("TRUSTED_PROXIES", "10.0.0.0/8, 2001:db8::/32");
      ("HSTS_MAX_AGE_SECONDS", "31536000");
      ("CONTENT_SECURITY_POLICY", "default-src 'self'");
    ]
  in
  let cfg1 =
    match Cfg.decode (Cfg.Source.of_assoc base_env) with
    | Ok c -> c
    | Error errs -> Alcotest.fail (Cfg.Boot_error.to_human_string errs)
  in
  Alcotest.(check (list string))
    "decoded trusted_proxies"
    [ "10.0.0.0/8"; "2001:db8::/32" ]
    (Http.Trusted_proxy.to_canonical_strings cfg1.trusted_proxies);
  Alcotest.(check int) "decoded hsts_max_age_s" 31_536_000 cfg1.hsts_max_age_s;
  Alcotest.(check (option string))
    "decoded csp_override" (Some "default-src 'self'") cfg1.csp_override;

  (* Permuting TRUSTED_PROXIES order produces identical fingerprint *)
  let permuted_env =
    List.map
      (fun (k, v) ->
        if String.equal k "TRUSTED_PROXIES" then (k, "2001:db8::/32, 10.0.0.1/8")
        else (k, v))
      base_env
  in
  let cfg2 =
    match Cfg.decode (Cfg.Source.of_assoc permuted_env) with
    | Ok c -> c
    | Error errs -> Alcotest.fail (Cfg.Boot_error.to_human_string errs)
  in
  Alcotest.(check string)
    "permuted CIDRs normalize to identical fingerprint" (Cfg.fingerprint cfg1)
    (Cfg.fingerprint cfg2);

  (* Changing HSTS or CSP changes fingerprint *)
  let cfg3 = { cfg1 with hsts_max_age_s = 86_400 } in
  Alcotest.(check bool)
    "HSTS mutation changes fingerprint" false
    (String.equal (Cfg.fingerprint cfg1) (Cfg.fingerprint cfg3));

  (* Invalid TRUSTED_PROXIES accumulates all bad tokens in Boot_error.t *)
  let bad_env =
    List.map
      (fun (k, v) ->
        if String.equal k "TRUSTED_PROXIES" then (k, "bad-one, 10.0.0.0/99")
        else if String.equal k "HSTS_MAX_AGE_SECONDS" then (k, "-5")
        else (k, v))
      base_env
  in
  match Cfg.decode (Cfg.Source.of_assoc bad_env) with
  | Ok _ -> Alcotest.fail "Expected Boot_error on invalid TRUSTED_PROXIES/HSTS"
  | Error issues ->
      let tp_issues =
        List.filter
          (fun (i : Cfg.Boot_error.issue) ->
            String.equal i.key "TRUSTED_PROXIES")
          issues
      in
      let hsts_issues =
        List.filter
          (fun (i : Cfg.Boot_error.issue) ->
            String.equal i.key "HSTS_MAX_AGE_SECONDS")
          issues
      in
      Alcotest.(check int)
        "accumulated 2 TRUSTED_PROXIES issues" 2 (List.length tp_issues);
      Alcotest.(check int)
        "accumulated 1 HSTS issue" 1 (List.length hsts_issues)

(* ---- 2. Production_500_redaction ---- *)

let test_production_500_redaction_and_cancellation () =
  Printexc.record_backtrace true;
  Eio_main.run @@ fun _stdenv ->
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_700_000_000.0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in

  let raw_app_key = "K9mP2xQ7vL4nR8tW1zB5cF3hJ6yD0sAe" in
  let b64_app_key = Base64.encode_string raw_app_key in
  let hex_app_key = hex_of_string raw_app_key in
  let hex_upper_key = String.uppercase_ascii hex_app_key in
  let db_pw = "SuperSecretPgPass_9981!" in
  let db_url =
    Printf.sprintf "postgresql://camavel_user:%s@db.internal:5432/prod_db" db_pw
  in
  let cfg =
    Cfg.make_test ~app_env:Cfg.App_env.Production ~app_key_raw:raw_app_key
      ~database_url:db_url ()
  in
  let extra_token =
    Result.get_ok (Camavel.Secret.of_nonempty_token "tok_live_9876543210abcdef")
  in
  let scrubber =
    Eb.make_scrubber cfg |> fun s ->
    Eb.with_extra_secrets s [ ("stripe", extra_token) ]
  in

  let logged : Eb.scrubbed_log_entry list ref = ref [] in
  let on_log entry = logged := entry :: !logged in

  (* 1. Eio.Cancel.Cancelled re-raised untouched without logging a 500 *)
  let cancel_handler =
    Eb.wrap ~app_env:Cfg.App_env.Production ~clock ~scrubber ~on_log
      (fun _req -> raise (Eio.Cancel.Cancelled (Failure "deadline")))
  in
  let cancelled_ok =
    try
      ignore (cancel_handler (Http.Request.make ~meth:GET ~target:"/" ()));
      false
    with Eio.Cancel.Cancelled _ -> true
  in
  Alcotest.(check bool) "Eio.Cancel.Cancelled re-raised" true cancelled_ok;
  Alcotest.(check int) "Cancelled did not log 500" 0 (List.length !logged);

  (* 2. Gate.Forbidden -> 403, Payload_too_large -> 413 + Connection: close, Record_not_found -> 404 *)
  let translate_handler =
    Eb.wrap ~app_env:Cfg.App_env.Production ~clock ~scrubber ~on_log (fun req ->
        match Http.Request.path req with
        | "/api/forbid" ->
            Gate.authorize_exn (Gate.deny "Owner required.");
            Http.Response.empty Http.Status.ok
        | "/api/large" ->
            raise
              (Http.Payload_too_large
                 { max_bytes = 65_536; observed_bytes = 70_000 })
        | "/api/missing" ->
            raise
              (Camavel_db.Error.Record_not_found
                 { resource = "post"; id = "p-404" })
        | _ -> Http.Response.empty Http.Status.ok)
  in
  let r_403 =
    translate_handler (Http.Request.make ~meth:GET ~target:"/api/forbid" ())
  in
  Alcotest.(check int) "Gate.Forbidden -> 403" 403 (Http.Response.status r_403);
  let r_413 =
    translate_handler (Http.Request.make ~meth:POST ~target:"/api/large" ())
  in
  Alcotest.(check int)
    "Payload_too_large -> 413" 413
    (Http.Response.status r_413);
  Alcotest.(check (option string))
    "413 Connection: close" (Some "close")
    (Http.Response.header r_413 "Connection");
  let r_404 =
    translate_handler (Http.Request.make ~meth:GET ~target:"/api/missing" ())
  in
  Alcotest.(check int)
    "Record_not_found -> 404" 404
    (Http.Response.status r_404);
  Alcotest.(check int)
    "expected exceptions did not log 500" 0 (List.length !logged);

  (* 3. Unhandled exception with secrets, DB URL, SQL, and headers across HTML, Inertia, and API *)
  let explosive_msg =
    Printf.sprintf
      "query failed on %s with raw=%s b64=%s hex=%s HEX=%s \
       extra=tok_live_9876543210abcdef Cookie: camavel_session=secretcookie123\n\
       Authorization: Bearer supersecretbearer\n\
       SELECT id, password_hash FROM users WHERE email = 'ada@example.com'; \
       UPDATE posts SET title = 'x' WHERE id = '1'"
      db_url raw_app_key b64_app_key hex_app_key hex_upper_key
  in
  let boom_handler =
    Eb.wrap ~app_env:Cfg.App_env.Production ~clock ~scrubber ~on_log
      (fun _req -> failwith explosive_msg)
  in
  let forbidden_substrings =
    [
      raw_app_key;
      b64_app_key;
      hex_app_key;
      hex_upper_key;
      db_pw;
      "tok_live_9876543210abcdef";
      "secretcookie123";
      "supersecretbearer";
      "SELECT id, password_hash";
      "UPDATE posts SET";
      "Raised at";
      "Called from";
    ]
  in
  let check_no_leaks label text =
    List.iter
      (fun needle ->
        if contains_substring ~haystack:text ~needle then
          Alcotest.fail
            (Printf.sprintf "%s leaked forbidden substring %S in:\n%s" label
               needle text))
      forbidden_substrings
  in

  let targets =
    [
      ("HTML", Http.Request.make ~meth:GET ~target:"/posts/1" ());
      ( "Inertia",
        Http.Request.make ~meth:PATCH ~target:"/posts/1"
          ~headers:[ ("X-Inertia", "true") ]
          () );
      ( "API",
        Http.Request.make ~meth:PATCH ~target:"/api/posts/1"
          ~headers:[ ("Accept", "application/json") ]
          () );
    ]
  in
  List.iter
    (fun (label, req) ->
      logged := [];
      let resp = boom_handler req in
      Alcotest.(check int)
        (label ^ " status 500") 500
        (Http.Response.status resp);
      let err_ref =
        match Http.Response.header resp "X-Error-Ref" with
        | Some id ->
            Alcotest.(check bool)
              (label ^ " X-Error-Ref format err_<32-hex>")
              true
              (String.starts_with ~prefix:"err_" id && String.length id = 36);
            id
        | None -> Alcotest.fail (label ^ ": missing X-Error-Ref")
      in
      let corr_id =
        match Http.Response.header resp "X-Request-Id" with
        | Some id -> id
        | None -> Alcotest.fail (label ^ ": missing X-Request-Id")
      in
      Alcotest.(check (option string))
        (label ^ " Cache-Control") (Some "no-store, private")
        (Http.Response.header resp "Cache-Control");
      let body = Http.Response.body_string resp in
      check_no_leaks (label ^ " 500 body") body;
      (if String.equal label "HTML" then
         Alcotest.(check bool)
           (label ^ " body contains generic message")
           true
           (contains_substring ~haystack:body
              ~needle:"An unexpected error occurred.")
       else
         let parsed = Yojson.Safe.from_string body in
         let expected_keys = [ "correlationId"; "error"; "errorRef" ] in
         let actual_keys =
           Yojson.Safe.Util.keys parsed |> List.sort String.compare
         in
         Alcotest.(check (list string))
           (label ^ " strict production JSON keys")
           expected_keys actual_keys;
         Alcotest.(check string)
           (label ^ " error field") "internal_server_error"
           Yojson.Safe.Util.(member "error" parsed |> to_string);
         Alcotest.(check string)
           (label ^ " errorRef field")
           err_ref
           Yojson.Safe.Util.(member "errorRef" parsed |> to_string);
         Alcotest.(check string)
           (label ^ " correlationId field")
           corr_id
           Yojson.Safe.Util.(member "correlationId" parsed |> to_string));
      Alcotest.(check bool)
        (label ^ " body contains errorRef")
        true
        (contains_substring ~haystack:body ~needle:err_ref);
      Alcotest.(check bool)
        (label ^ " body contains correlationId")
        true
        (contains_substring ~haystack:body ~needle:corr_id);
      match !logged with
      | [ entry ] ->
          Alcotest.(check string)
            (label ^ " log errorRef") err_ref entry.error_ref;
          Alcotest.(check string)
            (label ^ " log correlationId")
            corr_id entry.correlation_id;
          let log_json_str = Yojson.Safe.to_string (Eb.to_log_json entry) in
          List.iter
            (fun needle ->
              if contains_substring ~haystack:log_json_str ~needle then
                Alcotest.fail
                  (Printf.sprintf "%s log JSON leaked %S in:\n%s" label needle
                     log_json_str))
            [
              raw_app_key;
              b64_app_key;
              hex_app_key;
              hex_upper_key;
              db_pw;
              "tok_live_9876543210abcdef";
              "secretcookie123";
              "supersecretbearer";
              "SELECT id, password_hash";
              "UPDATE posts SET";
            ];
          Alcotest.(check bool)
            (label ^ " log contains <REDACTED_SQL>")
            true
            (contains_substring ~haystack:entry.scrubbed_detail
               ~needle:"<REDACTED_SQL>")
      | _ -> Alcotest.fail (label ^ ": expected exactly 1 log entry"))
    targets;

  (* 4. Development/Test mode re-raises Secret_leak_detected untouched *)
  let leak_handler =
    Eb.wrap ~app_env:Cfg.App_env.Test ~clock ~scrubber ~on_log (fun _req ->
        raise
          (Http.Security.Response_leak_guard.Secret_leak_detected
             { marker = "app_key:raw" }))
  in
  let leak_reraised =
    try
      ignore (leak_handler (Http.Request.make ~meth:GET ~target:"/" ()));
      false
    with Http.Security.Response_leak_guard.Secret_leak_detected { marker } ->
      String.equal marker "app_key:raw"
  in
  Alcotest.(check bool)
    "Secret_leak_detected re-raised in Test mode" true leak_reraised

let test_qcheck_500_scrubbed_logs () =
  let raw_app_key = "Z7qW3eR5tY8uI2oP9aS4dF6gH1jK0lMn" in
  let b64_app_key = Base64.encode_string raw_app_key in
  let hex_app_key = hex_of_string raw_app_key in
  let db_pw = "PgPassSecret_4422" in
  let cfg =
    Cfg.make_test ~app_env:Cfg.App_env.Production ~app_key_raw:raw_app_key
      ~database_url:
        (Printf.sprintf "postgresql://app:%s@db.internal:5432/prod" db_pw)
      ()
  in
  let scrubber = Eb.make_scrubber cfg in
  let gen_noise =
    QCheck2.Gen.(string_size ~gen:(char_range 'a' 'z') (int_range 0 24))
  in
  let gen_case =
    QCheck2.Gen.(
      let* pfx = gen_noise in
      let* mid = gen_noise in
      let* sfx = gen_noise in
      let* variant = int_range 0 5 in
      return (pfx, mid, sfx, variant))
  in
  let prop =
    QCheck2.Test.make ~count:500
      ~name:"500 QCheck2 scrubbed log redaction checks" gen_case
      (fun (pfx, mid, sfx, variant) ->
        let payload, forbidden =
          match variant with
          | 0 -> (pfx ^ " " ^ raw_app_key ^ " " ^ sfx, raw_app_key)
          | 1 -> (pfx ^ " base64:" ^ b64_app_key ^ " " ^ sfx, b64_app_key)
          | 2 -> (pfx ^ " hex:" ^ hex_app_key ^ " " ^ sfx, hex_app_key)
          | 3 ->
              ( Printf.sprintf "%s postgres://svc:%s@10.0.0.5:5432/app %s" pfx
                  db_pw sfx,
                db_pw )
          | 4 ->
              ( Printf.sprintf "%s SELECT secret FROM %s WHERE id = '%s'; %s" pfx
                  (if mid = "" then "tbl" else mid)
                  sfx pfx,
                "SELECT secret FROM" )
          | _ ->
              ( Printf.sprintf "%s Cookie: sid=%s\nAuthorization: Bearer %s" pfx
                  (if mid = "" then "tok12345" else mid ^ "tok12345")
                  (if sfx = "" then "jwt98765" else sfx ^ "jwt98765"),
                "tok12345" )
        in
        let scrubbed = Eb.scrub_string scrubber payload in
        not (contains_substring ~haystack:scrubbed ~needle:forbidden))
  in
  QCheck2.Test.check_exn prop

let test_gate_authorize_channel_realtime_bridge () =
  let uid =
    match
      Camavel_shared.Ids.User_id.of_string
        "11111111-1111-4111-8111-111111111111"
    with
    | Ok u -> u
    | Error _ -> failwith "invalid uuid"
  in
  let principal : Camavel_http.Session.Principal.t =
    { user_id = uid; email = "alice@camavel.test"; email_verified_at = None }
  in
  let policy ~(principal : Camavel_http.Session.Principal.t) ~channel ~request:_
      =
    Camavel.Gate.allow_if
      (String.starts_with ~prefix:"user:" channel
      && String.equal principal.email "alice@camavel.test")
      ~reason:"Channel belongs to another user"
  in
  let authorizer = Camavel.Gate.authorize_channel policy in
  let hub = Camavel_http.Realtime.Hub.create ~authorizer () in
  let req = Camavel_http.Request.make ~meth:GET ~target:"/sse" () in
  let allowed_resp =
    Camavel_http.Realtime.sse ~hub ~channel:"user:1" ~principal req
  in
  Alcotest.(check int)
    "allowed channel returns 200 SSE" 200
    (Camavel_http.Response.status allowed_resp);
  let denied_resp =
    Camavel_http.Realtime.sse ~hub ~channel:"admin:ops" ~principal req
  in
  Alcotest.(check int)
    "denied channel returns 403" 403
    (Camavel_http.Response.status denied_resp);
  Alcotest.(check bool)
    "to_realtime_decision Allow" true
    (Camavel.Gate.to_realtime_decision Camavel.Gate.allow = `Allow);
  Alcotest.(check bool)
    "to_realtime_decision Deny normalizes empty" true
    (match Camavel.Gate.to_realtime_decision (Camavel.Gate.Deny "   ") with
    | `Deny msg -> String.length msg > 0
    | `Allow -> false)

let test_error_ref_log_and_dev_pages () =
  Eio_main.run @@ fun _stdenv ->
  let mock_clock = Eio_mock.Clock.make () in
  Eio_mock.Clock.set_time mock_clock 1_700_000_000.0;
  let clock = (mock_clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let cfg =
    Cfg.make_test ~app_env:Cfg.App_env.Development
      ~app_key_raw:"0123456789abcdef0123456789abcdef" ()
  in
  let scrubber = Eb.make_scrubber cfg in
  let refs = List.init 5 (fun _ -> Eb.generate_error_ref ()) in
  List.iter
    (fun r ->
      Alcotest.(check int) "error ref length" 36 (String.length r);
      Alcotest.(check bool)
        "error ref prefix" true
        (String.starts_with ~prefix:"err_" r))
    refs;
  Alcotest.(check int)
    "error refs unique" 5
    (List.length (List.sort_uniq String.compare refs));
  let entry : Eb.scrubbed_log_entry =
    {
      error_ref = "err_0123456789abcdef0123456789abcdef";
      correlation_id = "corr-1";
      trace_id = Some "11112222333344445555666677778888";
      span_id = Some "9999aaaabbbbcccc";
      timestamp_rfc3339 = "2026-06-01T12:00:00.000Z";
      meth = "GET";
      path = "/posts";
      status = 500;
      exception_name = "Failure";
      scrubbed_detail = "boom";
      scrubbed_backtrace = Some "backtrace line";
    }
  in
  let json = Eb.to_log_json entry in
  let open Yojson.Safe.Util in
  Alcotest.(check int) "log schema" 1 (json |> member "schemaVersion" |> to_int);
  Alcotest.(check string)
    "log trace" "11112222333344445555666677778888"
    (json |> member "traceId" |> to_string);
  Alcotest.(check string)
    "log backtrace" "backtrace line"
    (json |> member "backtrace" |> to_string);
  let no_trace =
    Eb.to_log_json
      { entry with trace_id = None; span_id = None; scrubbed_backtrace = None }
  in
  Alcotest.(check bool)
    "log null trace" true
    (match no_trace |> member "traceId" with `Null -> true | _ -> false);

  Printexc.record_backtrace true;
  let logged = ref [] in
  let handler =
    Eb.wrap ~app_env:Cfg.App_env.Development ~clock ~scrubber
      ~on_log:(fun e -> logged := e :: !logged)
      (fun req ->
        match Http.Request.path req with
        | "/missing" ->
            raise
              (Camavel_db.Error.Record_not_found
                 { resource = "post"; id = "p-1" })
        | _ -> failwith "dev boom")
  in
  let missing_html =
    handler (Http.Request.make ~meth:GET ~target:"/missing" ())
  in
  Alcotest.(check int) "dev 404 status" 404 (Http.Response.status missing_html);
  Alcotest.(check bool)
    "dev 404 page" true
    (contains_substring
       ~haystack:(Http.Response.body_string missing_html)
       ~needle:"404 Not Found");
  let missing_json =
    handler
      (Http.Request.make ~meth:GET ~target:"/missing"
         ~headers:[ ("Accept", "application/json") ]
         ())
  in
  Alcotest.(check int)
    "dev 404 JSON status" 404
    (Http.Response.status missing_json);
  let boom = handler (Http.Request.make ~meth:GET ~target:"/boom" ()) in
  Alcotest.(check int) "dev 500 status" 500 (Http.Response.status boom);
  let boom_body = Http.Response.body_string boom in
  Alcotest.(check bool)
    "dev 500 error ref" true
    (contains_substring ~haystack:boom_body ~needle:"Error reference:");
  Alcotest.(check bool)
    "dev 500 backtrace" true
    (contains_substring ~haystack:boom_body ~needle:"dev boom");
  Alcotest.(check int) "dev threw logged once" 1 (List.length !logged);
  let guard = Eb.leak_guard_of_config cfg in
  (try
     Camavel_http.Security.Response_leak_guard.inspect_exn guard
       (Http.Response.text Http.Status.ok
          "leak 0123456789abcdef0123456789abcdef");
     Alcotest.fail "dev leak guard missed APP_KEY"
   with Camavel_http.Security.Response_leak_guard.Secret_leak_detected _ -> ());
  let prod_guard =
    Eb.leak_guard_of_config
      (Cfg.make_test ~app_env:Cfg.App_env.Production
         ~database_url:"postgresql://u:p@h/db" ())
  in
  Camavel_http.Security.Response_leak_guard.inspect_exn prod_guard
    (Http.Response.text Http.Status.ok "leak 0123456789abcdef0123456789abcdef")

let () =
  Alcotest.run "test_gate_and_redaction"
    [
      ( "Gate",
        [
          Alcotest.test_case "Gate combinators, Forbidden, and 403 responses"
            `Quick test_gate_combinators_and_responses;
          Alcotest.test_case
            "Config TRUSTED_PROXIES, HSTS, CSP decoding and fingerprint" `Quick
            test_config_security_keys_and_fingerprint;
          Alcotest.test_case "Gate.authorize_channel Realtime bridge" `Quick
            test_gate_authorize_channel_realtime_bridge;
        ] );
      ( "Production_500_redaction",
        [
          Alcotest.test_case
            "Cancelled passthrough, 403/404/413, production 500 \
             HTML/Inertia/API scrubbing, and dev leak trap"
            `Quick test_production_500_redaction_and_cancellation;
          Alcotest.test_case "QCheck2 500 scrubbed log redaction cases" `Quick
            test_qcheck_500_scrubbed_logs;
          Alcotest.test_case "error refs, log JSON, dev 404/500, leak guard"
            `Quick test_error_ref_log_and_dev_pages;
        ] );
    ]
