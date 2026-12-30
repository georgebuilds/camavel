type t = {
  dialect : Dialect.t;
  uri : Uri.t;
  redacted : string;
  fingerprint_input : string;
}

type malformed_uri_detail = { redacted_input : string; reason : string }
type unsupported_scheme_detail = { scheme : string; redacted_input : string }
type redacted_input_detail = { redacted_input : string }

type error =
  [ `Empty
  | `Malformed_uri of malformed_uri_detail
  | `Unsupported_scheme of unsupported_scheme_detail
  | `Missing_postgres_host of redacted_input_detail
  | `Missing_sqlite_target of redacted_input_detail ]

let redacted_token = "<REDACTED>"

let is_sensitive_key key =
  let norm s = String.lowercase_ascii (String.trim s) in
  let check k =
    match norm k with
    | "password" | "pass" | "pwd" | "sslpassword" | "secret" | "token"
    | "api_key" ->
        true
    | _ -> false
  in
  check key || check (try Uri.pct_decode key with _ -> key)

let find_substring ~sub s =
  let sub_len = String.length sub in
  let s_len = String.length s in
  if sub_len = 0 then Some 0
  else if sub_len > s_len then None
  else
    let rec loop i =
      if i + sub_len > s_len then None
      else if String.sub s i sub_len = sub then Some i
      else loop (i + 1)
    in
    loop 0

let find_first_char_from s start pred =
  let len = String.length s in
  let rec loop i =
    if i >= len then len else if pred s.[i] then i else loop (i + 1)
  in
  loop start

let find_last_char_in s start stop target =
  let rec loop i =
    if i < start then None else if s.[i] = target then Some i else loop (i - 1)
  in
  loop (stop - 1)

let find_first_char_in s start stop target =
  let rec loop i =
    if i >= stop then None else if s.[i] = target then Some i else loop (i + 1)
  in
  loop start

let scrub_authority authority =
  let len = String.length authority in
  match find_last_char_in authority 0 len '@' with
  | None -> authority
  | Some at_pos -> (
      match find_first_char_in authority 0 at_pos ':' with
      | None -> authority
      | Some colon_pos ->
          let user = String.sub authority 0 (colon_pos + 1) in
          let host_part = String.sub authority at_pos (len - at_pos) in
          user ^ redacted_token ^ host_part)

let scrub_query_string q =
  let buf = Buffer.create (String.length q) in
  let len = String.length q in
  let scrub_pair pair =
    match String.index_opt pair '=' with
    | None -> Buffer.add_string buf pair
    | Some eq_idx ->
        let k = String.sub pair 0 eq_idx in
        if is_sensitive_key k then (
          Buffer.add_string buf k;
          Buffer.add_char buf '=';
          Buffer.add_string buf redacted_token)
        else Buffer.add_string buf pair
  in
  let rec loop i start =
    if i >= len then (
      if start <= len then scrub_pair (String.sub q start (len - start)))
    else
      match q.[i] with
      | ('&' | ';') as sep ->
          scrub_pair (String.sub q start (i - start));
          Buffer.add_char buf sep;
          loop (i + 1) (i + 1)
      | _ -> loop (i + 1) start
  in
  loop 0 0;
  Buffer.contents buf

let scrub_rest rest =
  match String.index_opt rest '?' with
  | None -> rest
  | Some q_idx -> (
      let before_q = String.sub rest 0 (q_idx + 1) in
      let after_q =
        String.sub rest (q_idx + 1) (String.length rest - q_idx - 1)
      in
      match String.index_opt after_q '#' with
      | None -> before_q ^ scrub_query_string after_q
      | Some h_idx ->
          let q_part = String.sub after_q 0 h_idx in
          let frag = String.sub after_q h_idx (String.length after_q - h_idx) in
          before_q ^ scrub_query_string q_part ^ frag)

let redact_raw raw =
  match find_substring ~sub:"://" raw with
  | Some sep_idx ->
      let prefix = String.sub raw 0 (sep_idx + 3) in
      let auth_start = sep_idx + 3 in
      let auth_end =
        find_first_char_from raw auth_start (function
          | '/' | '?' | '#' -> true
          | _ -> false)
      in
      let authority = String.sub raw auth_start (auth_end - auth_start) in
      let rest = String.sub raw auth_end (String.length raw - auth_end) in
      if
        (not (String.contains authority '@'))
        && String.contains rest '@'
        && String.contains authority ':'
      then prefix ^ redacted_token
      else prefix ^ scrub_authority authority ^ scrub_rest rest
  | None ->
      let auth_end =
        find_first_char_from raw 0 (function
          | '/' | '?' | '#' -> true
          | _ -> false)
      in
      let head = String.sub raw 0 auth_end in
      let rest = String.sub raw auth_end (String.length raw - auth_end) in
      scrub_authority head ^ scrub_rest rest

let has_invalid_chars s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else
      let code = Char.code s.[i] in
      if code <= 0x20 || code >= 0x7f then true else loop (i + 1)
  in
  loop 0

let validate_host_port authority =
  let len = String.length authority in
  let host_port =
    match find_last_char_in authority 0 len '@' with
    | None -> authority
    | Some at_pos -> String.sub authority (at_pos + 1) (len - at_pos - 1)
  in
  if String.length host_port = 0 then Ok ("", None)
  else if host_port.[0] = '[' then
    match String.index_opt host_port ']' with
    | None -> Error "unterminated IPv6 host literal"
    | Some close_idx -> (
        let host = String.sub host_port 0 (close_idx + 1) in
        let after = close_idx + 1 in
        if after = String.length host_port then Ok (host, None)
        else if host_port.[after] <> ':' then
          Error "unexpected characters after IPv6 host literal"
        else
          let port_str =
            String.sub host_port (after + 1)
              (String.length host_port - after - 1)
          in
          if port_str = "" then Error "empty port number"
          else
            match int_of_string_opt port_str with
            | Some p when p >= 1 && p <= 65535 -> Ok (host, Some p)
            | _ -> Error "port must be an integer between 1 and 65535")
  else
    match String.rindex_opt host_port ':' with
    | None -> Ok (host_port, None)
    | Some colon_idx -> (
        let host = String.sub host_port 0 colon_idx in
        let port_str =
          String.sub host_port (colon_idx + 1)
            (String.length host_port - colon_idx - 1)
        in
        if port_str = "" then Error "empty port number"
        else
          let all_digits =
            let ok = ref true in
            String.iter
              (fun c -> if c < '0' || c > '9' then ok := false)
              port_str;
            !ok
          in
          if not all_digits then Error "port contains non-numeric characters"
          else
            match int_of_string_opt port_str with
            | Some p when p >= 1 && p <= 65535 -> Ok (host, Some p)
            | _ -> Error "port must be an integer between 1 and 65535")

let normalize_non_secret_query uri =
  let pairs =
    Uri.query uri
    |> List.filter (fun (k, _) -> not (is_sensitive_key k))
    |> List.map (fun (k, vs) ->
        (String.lowercase_ascii k, List.sort String.compare vs))
    |> List.sort (fun (k1, _) (k2, _) -> String.compare k1 k2)
  in
  match pairs with
  | [] -> ""
  | _ ->
      let parts =
        List.concat_map
          (fun (k, vs) ->
            match vs with
            | [] -> [ Uri.pct_encode k ]
            | _ ->
                List.map (fun v -> Uri.pct_encode k ^ "=" ^ Uri.pct_encode v) vs)
          pairs
      in
      "?" ^ String.concat "&" parts

let parse raw =
  let trimmed = String.trim raw in
  if trimmed = "" then Error `Empty
  else
    let redacted_input = redact_raw trimmed in
    if has_invalid_chars trimmed then
      Error
        (`Malformed_uri
           {
             redacted_input;
             reason = "database URL contains whitespace or control characters";
           })
    else
      let lower = String.lowercase_ascii trimmed in
      if lower = "sqlite3::memory:" || lower = "sqlite::memory:" then
        let uri = Uri.of_string "sqlite3::memory:" in
        Ok
          {
            dialect = Dialect.Sqlite;
            uri;
            redacted = "sqlite3::memory:";
            fingerprint_input = "sqlite3::memory:";
          }
      else
        match find_substring ~sub:"://" trimmed with
        | None -> (
            match String.index_opt trimmed ':' with
            | Some colon_idx when colon_idx > 0 -> (
                let scheme =
                  String.lowercase_ascii (String.sub trimmed 0 colon_idx)
                in
                match scheme with
                | "sqlite" | "sqlite3" ->
                    let target =
                      String.sub trimmed (colon_idx + 1)
                        (String.length trimmed - colon_idx - 1)
                    in
                    if target = "" then
                      Error (`Missing_sqlite_target { redacted_input })
                    else
                      Error
                        (`Malformed_uri
                           {
                             redacted_input;
                             reason =
                               "SQLite URL must use sqlite3://... or \
                                sqlite3::memory:";
                           })
                | "postgres" | "postgresql" ->
                    Error
                      (`Malformed_uri
                         {
                           redacted_input;
                           reason =
                             "PostgreSQL URL must use postgresql:// or \
                              postgres://";
                         })
                | _ -> Error (`Unsupported_scheme { scheme; redacted_input }))
            | _ ->
                Error
                  (`Malformed_uri
                     { redacted_input; reason = "missing URI scheme" }))
        | Some sep_idx -> (
            let scheme =
              String.lowercase_ascii (String.sub trimmed 0 sep_idx)
            in
            let auth_start = sep_idx + 3 in
            let auth_end =
              find_first_char_from trimmed auth_start (function
                | '/' | '?' | '#' -> true
                | _ -> false)
            in
            let authority =
              String.sub trimmed auth_start (auth_end - auth_start)
            in
            let rest =
              String.sub trimmed auth_end (String.length trimmed - auth_end)
            in
            match scheme with
            | "postgres" | "postgresql" -> (
                match validate_host_port authority with
                | Error reason ->
                    Error (`Malformed_uri { redacted_input; reason })
                | Ok (host, port_opt) ->
                    if host = "" then
                      Error (`Missing_postgres_host { redacted_input })
                    else
                      let uri = Uri.of_string trimmed in
                      let norm_host = String.lowercase_ascii host in
                      let port_part =
                        match port_opt with
                        | Some p -> Printf.sprintf ":%d" p
                        | None -> ""
                      in
                      let path = Uri.path uri in
                      let query_part = normalize_non_secret_query uri in
                      let fingerprint_input =
                        Printf.sprintf "postgres://%s%s%s%s" norm_host port_part
                          path query_part
                      in
                      Ok
                        {
                          dialect = Dialect.Postgres;
                          uri;
                          redacted = redacted_input;
                          fingerprint_input;
                        })
            | "sqlite" | "sqlite3" ->
                let target_end =
                  find_first_char_from trimmed auth_start (function
                    | '?' | '#' -> true
                    | _ -> false)
                in
                let target =
                  String.sub trimmed auth_start (target_end - auth_start)
                in
                if target = "" then
                  Error (`Missing_sqlite_target { redacted_input })
                else
                  let normalized_raw = "sqlite3://" ^ authority ^ rest in
                  let driver_raw =
                    if authority = "" then normalized_raw
                    else "sqlite3:" ^ authority ^ rest
                  in
                  let uri = Uri.of_string driver_raw in
                  let query_part = normalize_non_secret_query uri in
                  let fingerprint_input =
                    Printf.sprintf "sqlite3://%s%s" target query_part
                  in
                  Ok
                    {
                      dialect = Dialect.Sqlite;
                      uri;
                      redacted = redact_raw normalized_raw;
                      fingerprint_input;
                    }
            | other ->
                Error (`Unsupported_scheme { scheme = other; redacted_input }))

let dialect t = t.dialect
let expose_uri_for_driver t = t.uri
let to_redacted_string t = t.redacted
let non_secret_fingerprint_input t = t.fingerprint_input

let equal a b =
  Dialect.equal a.dialect b.dialect
  && String.equal (Uri.to_string a.uri) (Uri.to_string b.uri)

let pp fmt t = Format.pp_print_string fmt t.redacted

let error_to_string = function
  | `Empty -> "database URL cannot be empty"
  | `Malformed_uri { redacted_input; reason } ->
      Printf.sprintf "malformed database URL %S: %s" redacted_input reason
  | `Unsupported_scheme { scheme; redacted_input } ->
      Printf.sprintf
        "unsupported database URL scheme %S in %S (expected postgresql://, \
         postgres://, sqlite3://, or sqlite://)"
        scheme redacted_input
  | `Missing_postgres_host { redacted_input } ->
      Printf.sprintf "PostgreSQL database URL %S is missing a hostname"
        redacted_input
  | `Missing_sqlite_target { redacted_input } ->
      Printf.sprintf
        "SQLite database URL %S is missing a file path or :memory: target"
        redacted_input

let pp_error fmt err = Format.pp_print_string fmt (error_to_string err)
