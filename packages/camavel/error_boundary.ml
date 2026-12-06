(* MIT License. Production HTTP error boundary, exception translator, and secret/SQL log scrubber. *)

type scrubbed_log_entry = {
  error_id : string;
  timestamp_rfc3339 : string;
  meth : string;
  path : string;
  status : int;
  exception_name : string;
  scrubbed_detail : string;
  scrubbed_backtrace : string option;
}

type scrubber = { literals : string list }

let () = Mirage_crypto_rng_unix.use_default ()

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

let dedup_sort_longest literals =
  literals
  |> List.filter (fun s -> String.length s > 0)
  |> List.sort_uniq String.compare
  |> List.sort (fun a b ->
      let c = Int.compare (String.length b) (String.length a) in
      if c <> 0 then c else String.compare a b)

let make_scrubber (cfg : Config.t) =
  let app_key_lits = List.map snd (secret_encodings "app_key" cfg.app_key) in
  let db_lits = List.map snd (db_password_literals cfg.database_url) in
  { literals = dedup_sort_longest (app_key_lits @ db_lits) }

let with_extra_secrets scrubber extras =
  let extra_lits =
    List.concat_map
      (fun (label, secret) -> List.map snd (secret_encodings label secret))
      extras
  in
  { literals = dedup_sort_longest (scrubber.literals @ extra_lits) }

let leak_guard_of_config ?(extra_secrets = []) (cfg : Config.t) =
  match cfg.app_env with
  | Config.App_env.Production ->
      Camavel_http.Security.Response_leak_guard.disabled
  | Config.App_env.Development | Config.App_env.Test ->
      let pairs =
        secret_encodings "app_key" cfg.app_key
        @ db_password_literals cfg.database_url
        @ List.concat_map
            (fun (label, secret) -> secret_encodings label secret)
            extra_secrets
      in
      Camavel_http.Security.Response_leak_guard.create ~sensitive_literals:pairs
        ()

let replace_all ~needle ~replacement haystack =
  let nlen = String.length needle in
  let hlen = String.length haystack in
  if nlen = 0 || nlen > hlen then haystack
  else
    let buf = Buffer.create hlen in
    let rec loop i =
      if i > hlen - nlen then Buffer.add_substring buf haystack i (hlen - i)
      else if String.sub haystack i nlen = needle then (
        Buffer.add_string buf replacement;
        loop (i + nlen))
      else (
        Buffer.add_char buf haystack.[i];
        loop (i + 1))
    in
    loop 0;
    Buffer.contents buf

let is_uri_char = function
  | ' ' | '\t' | '\r' | '\n' | '"' | '\'' | '<' | '>' | ')' | ']' | '}' | ',' ->
      false
  | c ->
      let code = Char.code c in
      code > 0x20 && code < 0x7f

let uri_schemes =
  [
    "postgresql://";
    "postgres://";
    "sqlite3://";
    "sqlite://";
    "https://";
    "http://";
    "redis://";
    "rediss://";
    "amqp://";
    "amqps://";
  ]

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

let scrub_embedded_uris s =
  let len = String.length s in
  let buf = Buffer.create len in
  let rec loop i =
    if i >= len then ()
    else
      match
        List.find_opt (fun sch -> matches_prefix_ci ~prefix:sch s i) uri_schemes
      with
      | None ->
          Buffer.add_char buf s.[i];
          loop (i + 1)
      | Some _ ->
          let j = ref i in
          while !j < len && is_uri_char s.[!j] do
            incr j
          done;
          (* Strip trailing colon/semicolon/period punctuation not part of URI *)
          while
            !j > i && (s.[!j - 1] = ':' || s.[!j - 1] = ';' || s.[!j - 1] = '.')
          do
            decr j
          done;
          let token = String.sub s i (!j - i) in
          let redacted = Camavel_db.Database_url.redact_raw token in
          Buffer.add_string buf redacted;
          loop !j
  in
  loop 0;
  Buffer.contents buf

let sensitive_header_prefixes =
  [ "set-cookie"; "cookie"; "authorization"; "x-csrf-token"; "x-xsrf-token" ]

let is_word_char = function
  | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '-' -> true
  | _ -> false

let is_escaped_ws_boundary s i =
  i >= 2
  && s.[i - 2] = '\\'
  && (s.[i - 1] = 'n' || s.[i - 1] = 'r' || s.[i - 1] = 't')

let is_header_boundary s i =
  i = 0 || (not (is_word_char s.[i - 1])) || is_escaped_ws_boundary s i

let scrub_sensitive_headers s =
  let len = String.length s in
  let buf = Buffer.create len in
  let rec loop i =
    if i >= len then ()
    else
      let matched =
        if is_header_boundary s i then
          List.find_opt
            (fun h ->
              let hlen = String.length h in
              matches_prefix_ci ~prefix:h s i
              && i + hlen < len
              && s.[i + hlen] = ':')
            sensitive_header_prefixes
        else None
      in
      match matched with
      | None ->
          Buffer.add_char buf s.[i];
          loop (i + 1)
      | Some h ->
          let hlen = String.length h in
          Buffer.add_substring buf s i (hlen + 1);
          Buffer.add_string buf " <REDACTED>";
          let j = ref (i + hlen + 1) in
          while
            !j < len
            && s.[!j] <> '\n'
            && s.[!j] <> '\r'
            && s.[!j] <> '"'
            && s.[!j] <> '}'
            && not
                 (s.[!j] = '\\'
                 && !j + 1 < len
                 && (s.[!j + 1] = 'n' || s.[!j + 1] = 'r'))
          do
            incr j
          done;
          loop !j
  in
  loop 0;
  Buffer.contents buf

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
  let step1 =
    List.fold_left
      (fun acc lit -> replace_all ~needle:lit ~replacement:"<REDACTED>" acc)
      raw scrubber.literals
  in
  let step2 = scrub_embedded_uris step1 in
  let step3 = scrub_sensitive_headers step2 in
  scrub_sql_statements step3

let to_log_json entry =
  let base =
    [
      ("schemaVersion", `Int 1);
      ("level", `String "error");
      ("errorId", `String entry.error_id);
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

let new_error_id () =
  let raw = Mirage_crypto_rng.generate 16 in
  "err_" ^ hex_of_string raw

let rfc3339_utc_of_float now_s =
  match Ptime.of_float_s now_s with
  | Some pt -> Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:0 pt
  | None -> "1970-01-01T00:00:00Z"

let contains_ci ~sub s =
  let sub_l = String.lowercase_ascii sub in
  let s_l = String.lowercase_ascii s in
  let sub_len = String.length sub_l in
  let s_len = String.length s_l in
  if sub_len = 0 then true
  else if sub_len > s_len then false
  else
    let rec loop i =
      if i + sub_len > s_len then false
      else if String.sub s_l i sub_len = sub_l then true
      else loop (i + 1)
    in
    loop 0

let prefers_json_error req =
  let path = Camavel_http.Request.path req in
  let is_api =
    String.equal path "/api" || String.starts_with ~prefix:"/api/" path
  in
  let is_inertia =
    match Camavel_http.Request.header req "X-Inertia" with
    | Some v -> String.equal (String.lowercase_ascii (String.trim v)) "true"
    | None -> false
  in
  let accepts_json =
    match Camavel_http.Request.header req "Accept" with
    | Some v -> contains_ci ~sub:"application/json" v
    | None -> false
  in
  is_api || is_inertia || accepts_json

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

let production_500_response req ~error_id =
  let resp =
    if prefers_json_error req then
      Camavel_http.Response.json Camavel_http.Status.internal_server_error
        (`Assoc
           [
             ("error", `String "internal_server_error");
             ("message", `String "An unexpected error occurred.");
             ("errorId", `String error_id);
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
                       p [] [ text ("Error ID: " ^ error_id) ];
                     ];
                 ];
             ])
      in
      Camavel_http.Response.html Camavel_http.Status.internal_server_error doc
  in
  resp
  |> Camavel_http.Response.with_header "X-Error-Id" error_id
  |> Camavel_http.Response.with_header "Cache-Control" "no-store, private"

let diagnostic_500_response req (entry : scrubbed_log_entry) =
  let resp =
    if prefers_json_error req then
      let fields =
        [
          ("error", `String "internal_server_error");
          ("message", `String entry.scrubbed_detail);
          ("exception", `String entry.exception_name);
          ("errorId", `String entry.error_id);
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
                        p [] [ text ("Error ID: " ^ entry.error_id) ];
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
  |> Camavel_http.Response.with_header "X-Error-Id" entry.error_id
  |> Camavel_http.Response.with_header "Cache-Control" "no-store, private"

let wrap ~app_env ~clock ~scrubber ?on_log handler req =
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
      let raw_bt = Printexc.get_backtrace () in
      let error_id = new_error_id () in
      let timestamp_rfc3339 = rfc3339_utc_of_float (Eio.Time.now clock) in
      let exception_name = exception_name_of exn in
      let scrubbed_detail = scrub_string scrubber (Printexc.to_string exn) in
      let scrubbed_backtrace =
        let trimmed = String.trim raw_bt in
        if trimmed = "" then None else Some (scrub_string scrubber trimmed)
      in
      let entry =
        {
          error_id;
          timestamp_rfc3339;
          meth = Camavel_http.Method.to_string (Camavel_http.Request.meth req);
          path = scrub_string scrubber (Camavel_http.Request.path req);
          status = Camavel_http.Status.internal_server_error;
          exception_name;
          scrubbed_detail;
          scrubbed_backtrace;
        }
      in
      (match on_log with
      | Some log_fn -> log_fn entry
      | None -> prerr_endline (Yojson.Safe.to_string (to_log_json entry)));
      if Config.App_env.equal app_env Config.App_env.Production then
        production_500_response req ~error_id
      else diagnostic_500_response req entry
