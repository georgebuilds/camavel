(* MIT License. Production HTTP error boundary, exception translator, and secret/SQL log scrubber. *)

type scrubbed_log_entry = {
  error_ref : string;
  correlation_id : string;
  trace_id : string option;
  span_id : string option;
  timestamp_rfc3339 : string;
  meth : string;
  path : string;
  status : int;
  exception_name : string;
  scrubbed_detail : string;
  scrubbed_backtrace : string option;
}

type scrubber = Telemetry.Redactor.t

let error_ref_header_name = "X-Error-Ref"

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

let generate_error_ref () =
  Rng_init.ensure ();
  let raw = Mirage_crypto_rng.generate 16 in
  "err_" ^ hex_of_string raw

let secret_encodings label secret =
  let raw = Secret.expose_for_crypto secret in
  let b64_std = Base64.encode_string raw in
  let b64_url_nopad =
    Base64.encode_string ~alphabet:Base64.uri_safe_alphabet ~pad:false raw
  in
  let b64_url_pad =
    Base64.encode_string ~alphabet:Base64.uri_safe_alphabet ~pad:true raw
  in
  let hex_lo = hex_of_string raw in
  let hex_hi = String.uppercase_ascii hex_lo in
  [
    (label ^ ":base64_prefixed", "base64:" ^ b64_std);
    (label ^ ":hex_lo_prefixed", "hex:" ^ hex_lo);
    (label ^ ":hex_hi_prefixed", "hex:" ^ hex_hi);
    (label ^ ":raw", raw);
    (label ^ ":base64", b64_std);
    (label ^ ":base64url", b64_url_nopad);
    (label ^ ":base64url_pad", b64_url_pad);
    (label ^ ":hex_lo", hex_lo);
    (label ^ ":hex_hi", hex_hi);
  ]

let db_password_literals (db_url : Camavel_db.Database_url.t) =
  let uri = Camavel_db.Database_url.expose_uri_for_driver db_url in
  let acc = ref [] in
  let add label v =
    if String.length v > 0 then (
      acc := (label, v) :: !acc;
      let enc = Uri.pct_encode v in
      if not (String.equal enc v) then acc := (label ^ ":pct", enc) :: !acc;
      let dec = Uri.pct_decode v in
      if not (String.equal dec v) then acc := (label ^ ":dec", dec) :: !acc)
  in
  Option.iter (add "database_url:password") (Uri.password uri);
  List.iter
    (fun (k, vals) ->
      match String.lowercase_ascii k with
      | "password" | "pass" | "pwd" | "sslpassword" | "secret" | "token"
      | "api_key" ->
          List.iter (add ("database_url:query:" ^ k)) vals
      | _ -> ())
    (Uri.query uri);
  !acc

let make_scrubber (cfg : Config.t) = Telemetry.Redactor.create cfg

let with_extra_secrets scrubber extras =
  Telemetry.Redactor.with_extra_secrets scrubber extras

let leak_guard_of_config ?(extra_secrets = []) (cfg : Config.t) =
  match cfg.app_env with
  | Config.App_env.Production ->
      Camavel_http.Security.Response_leak_guard.disabled
  | Config.App_env.Development | Config.App_env.Test ->
      let metrics_pairs =
        match cfg.metrics_bearer_token with
        | Some tok -> secret_encodings "metrics_bearer_token" tok
        | None -> []
      in
      let pairs =
        secret_encodings "app_key" cfg.app_key
        @ metrics_pairs
        @ db_password_literals cfg.database_url
        @ List.concat_map
            (fun (label, secret) -> secret_encodings label secret)
            extra_secrets
      in
      Camavel_http.Security.Response_leak_guard.create ~sensitive_literals:pairs
        ()

let matches_prefix_ci ~prefix s pos =
  let plen = String.length prefix in
  let slen = String.length s in
  if pos + plen > slen then false
  else
    let rec loop i =
      if i >= plen then true
      else if Char.lowercase_ascii s.[pos + i] <> prefix.[i] then false
      else loop (i + 1)
    in
    loop 0

let is_word_char = function
  | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '-' -> true
  | _ -> false

let is_escaped_ws_boundary s i =
  i >= 2
  && s.[i - 2] = '\\'
  && (s.[i - 1] = 'n' || s.[i - 1] = 'r' || s.[i - 1] = 't')

let is_sql_word_boundary s i =
  i = 0 || (not (is_word_char s.[i - 1])) || is_escaped_ws_boundary s i

let match_keyword_ci s pos kw =
  let klen = String.length kw in
  let slen = String.length s in
  is_sql_word_boundary s pos
  && matches_prefix_ci ~prefix:kw s pos
  && (pos + klen = slen || not (is_word_char s.[pos + klen]))

let find_keyword_ci s ~from ~limit kw =
  let klen = String.length kw in
  let rec scan i =
    if i + klen > limit then None
    else if match_keyword_ci s i kw then Some i
    else scan (i + 1)
  in
  scan from

let find_sql_statement_end s ~from =
  let len = String.length s in
  let in_single = ref false in
  let i = ref from in
  let stop = ref false in
  while !i < len && not !stop do
    let c = s.[!i] in
    if !in_single then (
      if c = '\'' then in_single := false;
      incr i)
    else
      match c with
      | '\'' ->
          in_single := true;
          incr i
      | '\n' | '\r' | ';' | '"' | ')' -> stop := true
      | _ -> incr i
  done;
  !i

let scrub_sql_statements s =
  let len = String.length s in
  let buf = Buffer.create len in
  let rec loop i =
    if i >= len then ()
    else
      let is_sql_start =
        if match_keyword_ci s i "select" then
          let stmt_end = find_sql_statement_end s ~from:(i + 6) in
          Option.is_some
            (find_keyword_ci s ~from:(i + 6) ~limit:stmt_end "from")
          || (i + 7 < stmt_end && s.[i + 6] = ' ' && s.[i + 7] = '*')
        else if match_keyword_ci s i "insert" then
          let stmt_end = find_sql_statement_end s ~from:(i + 6) in
          Option.is_some
            (find_keyword_ci s ~from:(i + 6) ~limit:stmt_end "into")
        else if match_keyword_ci s i "update" then
          let stmt_end = find_sql_statement_end s ~from:(i + 6) in
          Option.is_some (find_keyword_ci s ~from:(i + 6) ~limit:stmt_end "set")
        else if match_keyword_ci s i "delete" then
          let stmt_end = find_sql_statement_end s ~from:(i + 6) in
          Option.is_some
            (find_keyword_ci s ~from:(i + 6) ~limit:stmt_end "from")
        else if match_keyword_ci s i "with" then
          let stmt_end = find_sql_statement_end s ~from:(i + 4) in
          Option.is_some
            (find_keyword_ci s ~from:(i + 4) ~limit:stmt_end "select")
        else false
      in
      if is_sql_start then (
        let stmt_end = find_sql_statement_end s ~from:i in
        Buffer.add_string buf "<REDACTED_SQL>";
        loop stmt_end)
      else (
        Buffer.add_char buf s.[i];
        loop (i + 1))
  in
  loop 0;
  Buffer.contents buf

let scrub_string scrubber raw =
  Telemetry.Redactor.scrub_string scrubber raw |> scrub_sql_statements

let to_log_json entry =
  let base =
    [
      ("schemaVersion", `Int 1);
      ("level", `String "error");
      ("errorRef", `String entry.error_ref);
      ("correlationId", `String entry.correlation_id);
      ( "traceId",
        match entry.trace_id with Some t -> `String t | None -> `Null );
      ("spanId", match entry.span_id with Some s -> `String s | None -> `Null);
      ("timestamp", `String entry.timestamp_rfc3339);
      ("method", `String entry.meth);
      ("path", `String entry.path);
      ("status", `Int entry.status);
      ("exception", `String entry.exception_name);
      ("detail", `String entry.scrubbed_detail);
    ]
  in
  let fields =
    match entry.scrubbed_backtrace with
    | Some bt -> base @ [ ("backtrace", `String bt) ]
    | None -> base
  in
  `Assoc fields

let rfc3339_utc_of_float now_s =
  match Ptime.of_float_s now_s with
  | Some pt -> Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:3 pt
  | None -> "1970-01-01T00:00:00.000Z"

let prefers_json_error = Camavel_http.Request.prefers_json

let exception_name_of = function
  | Camavel_db.Error.Db_error _ -> "Camavel_db.Error.Db_error"
  | Camavel_db.Error.Record_not_found _ -> "Camavel_db.Error.Record_not_found"
  | Camavel_db.Error.Tx_closed _ -> "Camavel_db.Error.Tx_closed"
  | Camavel_db.Error.Tx_concurrent_use _ -> "Camavel_db.Error.Tx_concurrent_use"
  | Camavel_db.Error.Nested_pool_checkout _ ->
      "Camavel_db.Error.Nested_pool_checkout"
  | Camavel_db.Error.Pool_acquire_timeout _ ->
      "Camavel_db.Error.Pool_acquire_timeout"
  | Camavel_db.Error.Pool_draining -> "Camavel_db.Error.Pool_draining"
  | Camavel_db.Error.Uncertain_commit _ -> "Camavel_db.Error.Uncertain_commit"
  | exn -> Printexc.exn_slot_name exn

let not_found_response req =
  let resp =
    if prefers_json_error req then
      Camavel_http.Response.json Camavel_http.Status.not_found
        (`Assoc
           [
             ("error", `String "not_found");
             ("message", `String "The requested resource was not found.");
           ])
    else
      let open Camavel_html in
      let doc =
        document
          (html
             [ lang "en" ]
             [
               head []
                 [ meta [ charset "utf-8" ]; title [] [ text "404 Not Found" ] ];
               body []
                 [
                   main []
                     [
                       h1 [] [ text "404 Not Found" ];
                       p [] [ text "The requested resource was not found." ];
                     ];
                 ];
             ])
      in
      Camavel_http.Response.html Camavel_http.Status.not_found doc
  in
  Camavel_http.Response.with_header "Cache-Control" "no-store, private" resp

let production_500_response req ~error_ref ~correlation_id =
  let resp =
    if prefers_json_error req then
      Camavel_http.Response.json Camavel_http.Status.internal_server_error
        (`Assoc
           [
             ("error", `String "internal_server_error");
             ("errorRef", `String error_ref);
             ("correlationId", `String correlation_id);
           ])
    else
      let open Camavel_html in
      let doc =
        document
          (html
             [ lang "en" ]
             [
               head []
                 [
                   meta [ charset "utf-8" ];
                   title [] [ text "500 Internal Server Error" ];
                 ];
               body []
                 [
                   main []
                     [
                       h1 [] [ text "500 Internal Server Error" ];
                       p [] [ text "An unexpected error occurred." ];
                       p [] [ text ("Error reference: " ^ error_ref) ];
                       p [] [ text ("Correlation ID: " ^ correlation_id) ];
                     ];
                 ];
             ])
      in
      Camavel_http.Response.html Camavel_http.Status.internal_server_error doc
  in
  resp
  |> Camavel_http.Response.with_header error_ref_header_name error_ref
  |> Camavel_http.Response.with_header Telemetry.Correlation_id.header_name
       correlation_id
  |> Camavel_http.Response.with_header "Cache-Control" "no-store, private"

let diagnostic_500_response req (entry : scrubbed_log_entry) =
  let resp =
    if prefers_json_error req then
      let fields =
        [
          ("error", `String "internal_server_error");
          ("message", `String entry.scrubbed_detail);
          ("exception", `String entry.exception_name);
          ("errorRef", `String entry.error_ref);
          ("correlationId", `String entry.correlation_id);
        ]
        @
        match entry.scrubbed_backtrace with
        | Some bt -> [ ("backtrace", `String bt) ]
        | None -> []
      in
      Camavel_http.Response.json Camavel_http.Status.internal_server_error
        (`Assoc fields)
    else
      let open Camavel_html in
      let bt_nodes =
        match entry.scrubbed_backtrace with
        | Some bt -> [ pre [] [ text bt ] ]
        | None -> []
      in
      let doc =
        document
          (html
             [ lang "en" ]
             [
               head []
                 [
                   meta [ charset "utf-8" ];
                   title [] [ text "500 Internal Server Error" ];
                 ];
               body []
                 [
                   main []
                     ([
                        h1 [] [ text "500 Internal Server Error" ];
                        p [] [ text ("Error reference: " ^ entry.error_ref) ];
                        p []
                          [ text ("Correlation ID: " ^ entry.correlation_id) ];
                        p []
                          [
                            text
                              (entry.exception_name ^ ": "
                             ^ entry.scrubbed_detail);
                          ];
                      ]
                     @ bt_nodes);
                 ];
             ])
      in
      Camavel_http.Response.html Camavel_http.Status.internal_server_error doc
  in
  resp
  |> Camavel_http.Response.with_header error_ref_header_name entry.error_ref
  |> Camavel_http.Response.with_header Telemetry.Correlation_id.header_name
       entry.correlation_id
  |> Camavel_http.Response.with_header "Cache-Control" "no-store, private"

let wrap ~app_env ~clock ~scrubber ?telemetry ?on_log handler req =
  try handler req with
  | Eio.Cancel.Cancelled _ as exn ->
      let bt = Printexc.get_raw_backtrace () in
      Printexc.raise_with_backtrace exn bt
  | Camavel_http.Security.Response_leak_guard.Secret_leak_detected _ as exn
    when not (Config.App_env.equal app_env Config.App_env.Production) ->
      let bt = Printexc.get_raw_backtrace () in
      Printexc.raise_with_backtrace exn bt
  | Camavel_http.Payload_too_large { max_bytes; _ } ->
      Camavel_http.Response.content_too_large_for_request ~max_bytes req
  | Gate.Forbidden err -> Gate.to_response req err
  | Camavel_db.Error.Record_not_found _ -> not_found_response req
  | exn ->
      let raw_bt = Printexc.get_raw_backtrace () in
      let bt_str = Printexc.raw_backtrace_to_string raw_bt in
      let error_ref = generate_error_ref () in
      let trace_ctx_opt = Telemetry.Correlation_id.current_trace_context () in
      let correlation_id, trace_id, span_id =
        match trace_ctx_opt with
        | Some ctx -> (ctx.correlation_id, Some ctx.trace_id, Some ctx.span_id)
        | None ->
            (Telemetry.Correlation_id.(to_string (generate ())), None, None)
      in
      let now_s =
        try Eio.Time.now clock
        with Stdlib.Effect.Unhandled _ -> Unix.gettimeofday ()
      in
      let timestamp_rfc3339 = rfc3339_utc_of_float now_s in
      let exception_name = exception_name_of exn in
      let scrubbed_detail = scrub_string scrubber (Printexc.to_string exn) in
      let scrubbed_backtrace =
        let trimmed = String.trim bt_str in
        if trimmed = "" then None else Some (scrub_string scrubber trimmed)
      in
      let meth =
        Camavel_http.Method.to_string (Camavel_http.Request.meth req)
      in
      let path = scrub_string scrubber (Camavel_http.Request.path req) in
      let entry =
        {
          error_ref;
          correlation_id;
          trace_id;
          span_id;
          timestamp_rfc3339;
          meth;
          path;
          status = Camavel_http.Status.internal_server_error;
          exception_name;
          scrubbed_detail;
          scrubbed_backtrace;
        }
      in
      Option.iter
        (fun t -> Telemetry.record_unhandled_exception t ~error_ref)
        telemetry;
      let log_fields =
        [
          ("method", `String meth);
          ("path", `String path);
          ("status", `Int Camavel_http.Status.internal_server_error);
          ("exception", `String exception_name);
          ("detail", `String scrubbed_detail);
        ]
        @
        match scrubbed_backtrace with
        | Some bt -> [ ("backtrace", `String bt) ]
        | None -> []
      in
      let emit_structured_error () =
        Telemetry.Log.error ~component:"http.error_boundary"
          ~event:"http.unhandled_exception" ~error_ref ~fields:log_fields
          (Printf.sprintf "Unhandled exception on %s %s" meth path)
      in
      (match trace_ctx_opt with
      | Some _ -> emit_structured_error ()
      | None -> (
          match Telemetry.Correlation_id.of_header correlation_id with
          | Ok cid -> (
              try
                Telemetry.Correlation_id.with_correlation_id cid
                  emit_structured_error
              with Stdlib.Effect.Unhandled _ -> emit_structured_error ())
          | Error _ -> emit_structured_error ()));
      Option.iter (fun log_fn -> log_fn entry) on_log;
      if Config.App_env.equal app_env Config.App_env.Production then
        production_500_response req ~error_ref ~correlation_id
      else diagnostic_500_response req entry
