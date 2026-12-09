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

let is_all_zero_bytes s =
  let len = String.length s in
  let rec loop i =
    if i >= len then true
    else if Char.code s.[i] <> 0 then false
    else loop (i + 1)
  in
  loop 0

let generate_nonzero_hex n_bytes =
  Rng_init.ensure ();
  let rec draw () =
    let raw = Mirage_crypto_rng.generate n_bytes in
    if is_all_zero_bytes raw then draw () else hex_of_string raw
  in
  draw ()

module Correlation_id = struct
  type t = string

  let header_name = "X-Request-Id"
  let traceparent_header_name = "traceparent"
  let generate () = generate_nonzero_hex 16

  let generate_uuid_v4 () =
    Rng_init.ensure ();
    let raw = Mirage_crypto_rng.generate 16 in
    let b = Bytes.of_string raw in
    let b6 = Char.code (Bytes.get b 6) in
    let b8 = Char.code (Bytes.get b 8) in
    Bytes.set b 6 (Char.chr (b6 land 0x0f lor 0x40));
    Bytes.set b 8 (Char.chr (b8 land 0x3f lor 0x80));
    let h = hex_of_string (Bytes.to_string b) in
    Printf.sprintf "%s-%s-%s-%s-%s" (String.sub h 0 8) (String.sub h 8 4)
      (String.sub h 12 4) (String.sub h 16 4) (String.sub h 20 12)

  let new_trace_id () = generate_nonzero_hex 16
  let new_span_id () = generate_nonzero_hex 8
  let of_header raw = Camavel_db.Trace_context.validate_request_id raw
  let to_string t = t
  let equal = String.equal
  let pp fmt t = Format.pp_print_string fmt t

  let of_incoming_headers ~request_id ~traceparent () =
    let tp_opt =
      Option.bind traceparent Camavel_db.Trace_context.parse_traceparent
    in
    let req_id_opt =
      Option.bind request_id (fun raw ->
          match Camavel_db.Trace_context.validate_request_id raw with
          | Ok v -> Some v
          | Error _ -> None)
    in
    let span_id = new_span_id () in
    match (req_id_opt, tp_opt) with
    | Some cid, Some tp ->
        {
          Camavel_db.Trace_context.correlation_id = cid;
          trace_id = tp.trace_id;
          span_id;
          parent_span_id = Some tp.parent_id;
          sampled = tp.sampled;
        }
    | None, Some tp ->
        {
          Camavel_db.Trace_context.correlation_id = tp.trace_id;
          trace_id = tp.trace_id;
          span_id;
          parent_span_id = Some tp.parent_id;
          sampled = tp.sampled;
        }
    | Some cid, None ->
        let trace_id =
          match Camavel_db.Trace_context.trace_id_of_request_id_opt cid with
          | Some tid -> tid
          | None -> new_trace_id ()
        in
        {
          Camavel_db.Trace_context.correlation_id = cid;
          trace_id;
          span_id;
          parent_span_id = None;
          sampled = true;
        }
    | None, None ->
        let tid = new_trace_id () in
        {
          Camavel_db.Trace_context.correlation_id = tid;
          trace_id = tid;
          span_id;
          parent_span_id = None;
          sampled = true;
        }

  let current () = Camavel_db.Trace_context.current_correlation_id ()

  let current_or_sentinel () =
    match current () with Some id -> id | None -> "none"

  let current_trace_context () = Camavel_db.Trace_context.current ()

  let with_correlation_id id fn =
    let ctx =
      match Camavel_db.Trace_context.current () with
      | Some cur -> { cur with correlation_id = id }
      | None ->
          let trace_id =
            match Camavel_db.Trace_context.trace_id_of_request_id_opt id with
            | Some tid -> tid
            | None -> new_trace_id ()
          in
          {
            Camavel_db.Trace_context.correlation_id = id;
            trace_id;
            span_id = new_span_id ();
            parent_span_id = None;
            sampled = true;
          }
    in
    Camavel_db.Trace_context.with_context ctx fn

  let with_trace_context ctx fn = Camavel_db.Trace_context.with_context ctx fn
end

module Redactor = struct
  type t = { literals : string list; patterns : Re.re list }

  let min_secret_literal_len = 8

  let secret_encodings secret =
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
      "base64:" ^ b64_std;
      "hex:" ^ hex_lo;
      "hex:" ^ hex_hi;
      raw;
      b64_std;
      b64_url_nopad;
      b64_url_pad;
      hex_lo;
      hex_hi;
    ]
    |> List.filter (fun s -> String.length s >= min_secret_literal_len)

  let db_password_literals (db_url : Camavel_db.Database_url.t) =
    let uri = Camavel_db.Database_url.expose_uri_for_driver db_url in
    let acc = ref [] in
    let add v =
      if String.length v >= 6 then (
        acc := v :: !acc;
        let enc = Uri.pct_encode v in
        if not (String.equal enc v) then acc := enc :: !acc;
        let dec = Uri.pct_decode v in
        if not (String.equal dec v) then acc := dec :: !acc)
    in
    Option.iter add (Uri.password uri);
    List.iter
      (fun (k, vals) ->
        match String.lowercase_ascii k with
        | "password" | "pass" | "pwd" | "sslpassword" | "secret" | "token"
        | "api_key" ->
            List.iter add vals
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

  let create ?(extra_secrets = []) (cfg : Config.t) =
    let app_key_lits = secret_encodings cfg.app_key in
    let metrics_lits =
      match cfg.metrics_bearer_token with
      | Some sec -> secret_encodings sec
      | None -> []
    in
    let db_lits = db_password_literals cfg.database_url in
    let extra_lits =
      List.concat_map (fun (_label, sec) -> secret_encodings sec) extra_secrets
    in
    {
      literals =
        dedup_sort_longest (app_key_lits @ metrics_lits @ db_lits @ extra_lits);
      patterns = [];
    }

  let with_extra_secrets t extras =
    let extra_lits =
      List.concat_map (fun (_label, sec) -> secret_encodings sec) extras
    in
    { t with literals = dedup_sort_longest (t.literals @ extra_lits) }

  let compile_pattern pattern =
    try Re.Perl.compile_pat pattern
    with _ ->
      invalid_arg
        "Camavel.Telemetry.Redactor.add_pattern: invalid regular expression"

  let add_pattern t pattern =
    { t with patterns = t.patterns @ [ compile_pattern pattern ] }

  let with_patterns t patterns = List.fold_left add_pattern t patterns

  let exact_sensitive_keys =
    [
      "authorization";
      "proxy-authorization";
      "cookie";
      "set-cookie";
      "x-csrf-token";
      "x-xsrf-token";
      "x-api-key";
      "api_key";
      "api-key";
      "apikey";
      "private_key";
      "private-key";
      "privatekey";
      "database_url";
      "database-url";
      "databaseurl";
    ]

  let sensitive_single_tokens =
    [
      "password";
      "passwd";
      "pwd";
      "pass";
      "secret";
      "token";
      "apikey";
      "cookie";
      "authorization";
    ]

  let sensitive_token_pairs =
    [
      ("api", "key");
      ("private", "key");
      ("database", "url");
      ("set", "cookie");
      ("proxy", "authorization");
      ("csrf", "token");
      ("xsrf", "token");
    ]

  let tokenize_key s =
    let len = String.length s in
    let tokens = ref [] in
    let buf = Buffer.create 16 in
    let flush () =
      if Buffer.length buf > 0 then (
        tokens := String.lowercase_ascii (Buffer.contents buf) :: !tokens;
        Buffer.clear buf)
    in
    for i = 0 to len - 1 do
      let c = s.[i] in
      match c with
      | '_' | '-' | '.' | ':' | ' ' | '\t' | '/' -> flush ()
      | 'A' .. 'Z' ->
          (if Buffer.length buf > 0 then
             let prev = s.[i - 1] in
             let prev_is_lower_or_digit =
               (prev >= 'a' && prev <= 'z') || (prev >= '0' && prev <= '9')
             in
             let next_is_lower =
               i + 1 < len && s.[i + 1] >= 'a' && s.[i + 1] <= 'z'
             in
             if prev_is_lower_or_digit || next_is_lower then flush ());
          Buffer.add_char buf (Char.lowercase_ascii c)
      | _ -> Buffer.add_char buf (Char.lowercase_ascii c)
    done;
    flush ();
    List.rev !tokens

  let rec has_adjacent_pair pairs = function
    | a :: (b :: _ as rest) ->
        List.mem (a, b) pairs || has_adjacent_pair pairs rest
    | _ -> false

  let is_sensitive_key key =
    let lower = String.lowercase_ascii (String.trim key) in
    if List.mem lower exact_sensitive_keys then true
    else
      let toks = tokenize_key key in
      List.exists (fun tok -> List.mem tok sensitive_single_tokens) toks
      || has_adjacent_pair sensitive_token_pairs toks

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
    | ' ' | '\t' | '\r' | '\n' | '"' | '\'' | '<' | '>' | ')' | ']' | '}' | ','
      ->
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
          List.find_opt
            (fun sch -> matches_prefix_ci ~prefix:sch s i)
            uri_schemes
        with
        | None ->
            Buffer.add_char buf s.[i];
            loop (i + 1)
        | Some _ ->
            let j = ref i in
            while !j < len && is_uri_char s.[!j] do
              incr j
            done;
            while
              !j > i
              && (s.[!j - 1] = ':' || s.[!j - 1] = ';' || s.[!j - 1] = '.')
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
    [
      "proxy-authorization";
      "set-cookie";
      "cookie";
      "authorization";
      "x-csrf-token";
      "x-xsrf-token";
      "x-api-key";
    ]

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

  let sensitive_kv_prefixes =
    [ "password"; "passwd"; "secret"; "token"; "api_key"; "apikey" ]

  let scrub_sensitive_kv_pairs s =
    let len = String.length s in
    let buf = Buffer.create len in
    let rec loop i =
      if i >= len then ()
      else
        let matched =
          if is_header_boundary s i then
            List.find_opt
              (fun k ->
                let klen = String.length k in
                matches_prefix_ci ~prefix:k s i
                && i + klen < len
                && s.[i + klen] = '=')
              sensitive_kv_prefixes
          else None
        in
        match matched with
        | None ->
            Buffer.add_char buf s.[i];
            loop (i + 1)
        | Some k ->
            let klen = String.length k in
            Buffer.add_substring buf s i (klen + 1);
            Buffer.add_string buf "<REDACTED>";
            let j = ref (i + klen + 1) in
            while
              !j < len
              && s.[!j] <> ' '
              && s.[!j] <> '\t'
              && s.[!j] <> '\n'
              && s.[!j] <> '\r'
              && s.[!j] <> '&'
              && s.[!j] <> ';'
              && s.[!j] <> ','
              && s.[!j] <> '"'
              && s.[!j] <> '\''
              && s.[!j] <> ')'
              && s.[!j] <> '}'
            do
              incr j
            done;
            loop !j
    in
    loop 0;
    Buffer.contents buf

  let scrub_string t raw =
    let step1 =
      List.fold_left
        (fun acc lit -> replace_all ~needle:lit ~replacement:"<REDACTED>" acc)
        raw t.literals
    in
    let step_patterns =
      List.fold_left
        (fun acc pattern -> Re.replace_string pattern ~by:"<REDACTED>" acc)
        step1 t.patterns
    in
    let step2 = scrub_embedded_uris step_patterns in
    let step3 = scrub_sensitive_headers step2 in
    scrub_sensitive_kv_pairs step3

  let scrub_headers t headers =
    List.map
      (fun (k, v) ->
        if is_sensitive_key k then (k, "<REDACTED>") else (k, scrub_string t v))
      headers

  let rec scrub_yojson t (json : Yojson.Safe.t) : Yojson.Safe.t =
    match json with
    | `Assoc kvs ->
        `Assoc
          (List.map
             (fun (k, v) ->
               if is_sensitive_key k then (k, `String "<REDACTED>")
               else (k, scrub_yojson t v))
             kvs)
    | `List items -> `List (List.map (scrub_yojson t) items)
    | `String s -> `String (scrub_string t s)
    | (`Null | `Bool _ | `Int _ | `Intlit _ | `Float _) as prim -> prim
end

module Log = struct
  type format = Config.log_format = Json | Pretty

  let format_of_string = Config.log_format_of_string
  let format_to_string = Config.log_format_to_string
  let level_of_string = Config.log_level_of_string
  let level_to_string = Config.log_level_to_string

  let component_tag : string Logs.Tag.def =
    Logs.Tag.def "camavel.component" ~doc:"Telemetry component name"
      Format.pp_print_string

  let event_tag : string Logs.Tag.def =
    Logs.Tag.def "camavel.event" ~doc:"Telemetry event name"
      Format.pp_print_string

  let duration_ms_tag : float Logs.Tag.def =
    Logs.Tag.def "camavel.duration_ms" ~doc:"Operation duration in milliseconds"
      (fun fmt v -> Format.fprintf fmt "%.3f" v)

  let error_ref_tag : string Logs.Tag.def =
    Logs.Tag.def "camavel.error_ref" ~doc:"Operator errorRef identifier"
      Format.pp_print_string

  let fields_tag : (string * Yojson.Safe.t) list Logs.Tag.def =
    Logs.Tag.def "camavel.fields" ~doc:"Structured log fields" (fun fmt kvs ->
        Format.pp_print_string fmt (Yojson.Safe.to_string (`Assoc kvs)))

  let camavel_src = Logs.Src.create "camavel" ~doc:"Camavel structured logs"

  let now_rfc3339_ms ~clock =
    let now_s =
      try Eio.Time.now clock
      with Stdlib.Effect.Unhandled _ -> Unix.gettimeofday ()
    in
    match Ptime.of_float_s now_s with
    | Some pt -> Ptime.to_rfc3339 ~tz_offset_s:0 ~frac_s:3 pt
    | None -> "1970-01-01T00:00:00.000Z"

  let make_json_reporter ~clock ~redactor ~output () : Logs.reporter =
    let write_mu = Mutex.create () in
    let report src level ~over k msgf =
      let k_done () =
        over ();
        k ()
      in
      msgf @@ fun ?header:_ ?tags fmt ->
      let buf = Buffer.create 128 in
      let ppf = Format.formatter_of_buffer buf in
      Format.kfprintf
        (fun ppf ->
          Format.pp_print_flush ppf ();
          let raw_msg = Buffer.contents buf in
          let find_tag def =
            match tags with None -> None | Some ts -> Logs.Tag.find def ts
          in
          let component =
            match find_tag component_tag with
            | Some c -> c
            | None -> Logs.Src.name src
          in
          let event =
            match find_tag event_tag with Some e -> e | None -> "log"
          in
          let duration_json =
            match find_tag duration_ms_tag with
            | Some d when Float.is_finite d -> `Float d
            | _ -> `Null
          in
          let error_ref_opt = find_tag error_ref_tag in
          let fields_json =
            match find_tag fields_tag with
            | Some kvs -> Redactor.scrub_yojson redactor (`Assoc kvs)
            | None -> `Assoc []
          in
          let trace_ctx = Camavel_db.Trace_context.current () in
          let correlation_id =
            match trace_ctx with Some c -> c.correlation_id | None -> "none"
          in
          let trace_id_json =
            match trace_ctx with Some c -> `String c.trace_id | None -> `Null
          in
          let span_id_json =
            match trace_ctx with Some c -> `String c.span_id | None -> `Null
          in
          let scrubbed_msg = Redactor.scrub_string redactor raw_msg in
          let base =
            [
              ("timestamp", `String (now_rfc3339_ms ~clock));
              ("level", `String (level_to_string level));
              ("correlationId", `String correlation_id);
              ("traceId", trace_id_json);
              ("spanId", span_id_json);
            ]
            @ (match error_ref_opt with
              | Some ref_id -> [ ("errorRef", `String ref_id) ]
              | None -> [])
            @ [
                ("component", `String component);
                ("event", `String event);
                ("message", `String scrubbed_msg);
                ("durationMs", duration_json);
                ("fields", fields_json);
              ]
          in
          let line = Yojson.Safe.to_string (`Assoc base) in
          Mutex.lock write_mu;
          Fun.protect
            ~finally:(fun () -> Mutex.unlock write_mu)
            (fun () -> output line);
          k_done ())
        ppf fmt
    in
    { Logs.report }

  let make_pretty_reporter ~clock ~redactor ~output () : Logs.reporter =
    let write_mu = Mutex.create () in
    let report src level ~over k msgf =
      let k_done () =
        over ();
        k ()
      in
      msgf @@ fun ?header:_ ?tags fmt ->
      let buf = Buffer.create 128 in
      let ppf = Format.formatter_of_buffer buf in
      Format.kfprintf
        (fun ppf ->
          Format.pp_print_flush ppf ();
          let raw_msg = Buffer.contents buf in
          let find_tag def =
            match tags with None -> None | Some ts -> Logs.Tag.find def ts
          in
          let component =
            match find_tag component_tag with
            | Some c -> c
            | None -> Logs.Src.name src
          in
          let event =
            match find_tag event_tag with Some e -> e | None -> "log"
          in
          let corr = Correlation_id.current_or_sentinel () in
          let scrubbed_msg = Redactor.scrub_string redactor raw_msg in
          let err_part =
            match find_tag error_ref_tag with
            | Some r -> Printf.sprintf " errorRef=%s" r
            | None -> ""
          in
          let line =
            Printf.sprintf "%s [%s] [corr=%s] %s/%s:%s %s"
              (now_rfc3339_ms ~clock)
              (String.uppercase_ascii (level_to_string level))
              corr component event err_part scrubbed_msg
          in
          Mutex.lock write_mu;
          Fun.protect
            ~finally:(fun () -> Mutex.unlock write_mu)
            (fun () -> output line);
          k_done ())
        ppf fmt
    in
    { Logs.report }

  let install ~clock ~redactor ?(format = Json) ?(level = Logs.Info)
      ?(output = prerr_endline) () =
    Logs.set_level (Some level);
    let reporter =
      match format with
      | Json -> make_json_reporter ~clock ~redactor ~output ()
      | Pretty -> make_pretty_reporter ~clock ~redactor ~output ()
    in
    Logs.set_reporter reporter

  let emit ~level ~component ~event ?duration_ms ?error_ref ?fields msg =
    let tags =
      Logs.Tag.empty
      |> Logs.Tag.add component_tag component
      |> Logs.Tag.add event_tag event
      |> fun ts ->
      match duration_ms with
      | Some d -> Logs.Tag.add duration_ms_tag d ts
      | None -> ts
    in
    let tags =
      match error_ref with
      | Some r -> Logs.Tag.add error_ref_tag r tags
      | None -> tags
    in
    let tags =
      match fields with
      | Some fs -> Logs.Tag.add fields_tag fs tags
      | None -> tags
    in
    Logs.msg ~src:camavel_src level (fun m -> m ~tags "%s" msg)

  let debug ~component ~event ?duration_ms ?fields msg =
    emit ~level:Logs.Debug ~component ~event ?duration_ms ?fields msg

  let info ~component ~event ?duration_ms ?fields msg =
    emit ~level:Logs.Info ~component ~event ?duration_ms ?fields msg

  let warn ~component ~event ?duration_ms ?fields msg =
    emit ~level:Logs.Warning ~component ~event ?duration_ms ?fields msg

  let error ~component ~event ?duration_ms ?error_ref ?fields msg =
    emit ~level:Logs.Error ~component ~event ?duration_ms ?error_ref ?fields msg
end

module Hooks = struct
  type http_span = {
    trace_id : string;
    span_id : string;
    parent_span_id : string option;
    sampled : bool;
    correlation_id : string;
    meth : string;
    path : string;
    status : int;
    duration_ms : float;
    error_ref : string option;
  }

  type db_span = {
    trace_id : string option;
    span_id : string;
    parent_span_id : string option;
    sampled : bool;
    correlation_id : string;
    dialect : Camavel_db.Dialect.t;
    query_name : string;
    op : string;
    in_transaction : bool;
    duration_ms : float;
    succeeded : bool;
  }

  type job_stage =
    | Enqueued
    | Claimed
    | Succeeded
    | Retried of { delay_s : float; error : string }
    | Failed_archived of { poison : bool; error : string }
    | Lease_lost
    | Released_on_shutdown

  type job_span = {
    trace_id : string;
    span_id : string;
    parent_span_id : string option;
    sampled : bool;
    correlation_id : string;
    worker_id : string option;
    job_id : int64;
    queue : string;
    job_name : string;
    attempt : int;
    duration_ms : float option;
    stage : job_stage;
  }

  type t = {
    on_http_request : http_span -> unit;
    on_db_query : db_span -> unit;
    on_job_lifecycle : job_span -> unit;
  }

  let noop =
    {
      on_http_request = (fun _ -> ());
      on_db_query = (fun _ -> ());
      on_job_lifecycle = (fun _ -> ());
    }

  let run_isolated fn arg =
    try fn arg with Eio.Cancel.Cancelled _ as exn -> raise exn | _ -> ()

  let compose a b =
    {
      on_http_request =
        (fun sp ->
          run_isolated a.on_http_request sp;
          run_isolated b.on_http_request sp);
      on_db_query =
        (fun sp ->
          run_isolated a.on_db_query sp;
          run_isolated b.on_db_query sp);
      on_job_lifecycle =
        (fun sp ->
          run_isolated a.on_job_lifecycle sp;
          run_isolated b.on_job_lifecycle sp);
    }
end

module Metrics = struct
  type pool_snapshot = {
    dialect : string;
    max_size : int;
    in_use : int;
    idle : int;
    active_txs : int;
    poisoned_total : int;
    saturation_ratio : float;
  }

  type queue_snapshot = { ready_depth : int; oldest_lag_seconds : float }

  type snapshot = {
    uptime_seconds : float;
    http_requests_in_flight : int;
    http_requests_2xx_total : int;
    http_requests_3xx_total : int;
    http_requests_4xx_total : int;
    http_requests_5xx_total : int;
    http_request_duration_ms_total : float;
    http_unhandled_exceptions_total : int;
    db_queries_total : int;
    db_query_errors_total : int;
    db_query_duration_ms_total : float;
    jobs_enqueued_total : int;
    jobs_in_flight : int;
    jobs_succeeded_total : int;
    jobs_retried_total : int;
    jobs_failed_total : int;
    pool : pool_snapshot option;
    queue : queue_snapshot option;
  }

  let pool_to_yojson (p : pool_snapshot) : Yojson.Safe.t =
    `Assoc
      [
        ("dialect", `String p.dialect);
        ("maxSize", `Int p.max_size);
        ("inUse", `Int p.in_use);
        ("idle", `Int p.idle);
        ("activeTxs", `Int p.active_txs);
        ("poisonedTotal", `Int p.poisoned_total);
        ("saturationRatio", `Float p.saturation_ratio);
      ]

  let queue_to_yojson (q : queue_snapshot) : Yojson.Safe.t =
    `Assoc
      [
        ("readyDepth", `Int q.ready_depth);
        ("oldestLagSeconds", `Float q.oldest_lag_seconds);
      ]

  let snapshot_to_yojson (s : snapshot) : Yojson.Safe.t =
    `Assoc
      [
        ("schemaVersion", `Int 1);
        ("uptimeSeconds", `Float s.uptime_seconds);
        ("httpRequestsInFlight", `Int s.http_requests_in_flight);
        ("httpRequests2xxTotal", `Int s.http_requests_2xx_total);
        ("httpRequests3xxTotal", `Int s.http_requests_3xx_total);
        ("httpRequests4xxTotal", `Int s.http_requests_4xx_total);
        ("httpRequests5xxTotal", `Int s.http_requests_5xx_total);
        ("httpRequestDurationMsTotal", `Float s.http_request_duration_ms_total);
        ("httpUnhandledExceptionsTotal", `Int s.http_unhandled_exceptions_total);
        ("dbQueriesTotal", `Int s.db_queries_total);
        ("dbQueryErrorsTotal", `Int s.db_query_errors_total);
        ("dbQueryDurationMsTotal", `Float s.db_query_duration_ms_total);
        ("jobsEnqueuedTotal", `Int s.jobs_enqueued_total);
        ("jobsInFlight", `Int s.jobs_in_flight);
        ("jobsSucceededTotal", `Int s.jobs_succeeded_total);
        ("jobsRetriedTotal", `Int s.jobs_retried_total);
        ("jobsFailedTotal", `Int s.jobs_failed_total);
        ("pool", match s.pool with Some p -> pool_to_yojson p | None -> `Null);
        ( "queue",
          match s.queue with Some q -> queue_to_yojson q | None -> `Null );
      ]

  let snapshot_to_prometheus (s : snapshot) : string =
    let buf = Buffer.create 2048 in
    let add fmt = Printf.bprintf buf fmt in
    add "# HELP camavel_uptime_seconds Process uptime in seconds.\n";
    add "# TYPE camavel_uptime_seconds gauge\n";
    add "camavel_uptime_seconds %.3f\n" s.uptime_seconds;
    add
      "# HELP camavel_http_requests_in_flight Currently executing HTTP requests.\n";
    add "# TYPE camavel_http_requests_in_flight gauge\n";
    add "camavel_http_requests_in_flight %d\n" s.http_requests_in_flight;
    add
      "# HELP camavel_http_requests_total Completed HTTP requests partitioned \
       by status class.\n";
    add "# TYPE camavel_http_requests_total counter\n";
    add "camavel_http_requests_total{status_class=\"2xx\"} %d\n"
      s.http_requests_2xx_total;
    add "camavel_http_requests_total{status_class=\"3xx\"} %d\n"
      s.http_requests_3xx_total;
    add "camavel_http_requests_total{status_class=\"4xx\"} %d\n"
      s.http_requests_4xx_total;
    add "camavel_http_requests_total{status_class=\"5xx\"} %d\n"
      s.http_requests_5xx_total;
    add
      "# HELP camavel_http_request_duration_ms_total Cumulative HTTP request \
       latency in milliseconds.\n";
    add "# TYPE camavel_http_request_duration_ms_total counter\n";
    add "camavel_http_request_duration_ms_total %.3f\n"
      s.http_request_duration_ms_total;
    add
      "# HELP camavel_http_unhandled_exceptions_total Unhandled HTTP 500 \
       exceptions assigned an errorRef.\n";
    add "# TYPE camavel_http_unhandled_exceptions_total counter\n";
    add "camavel_http_unhandled_exceptions_total %d\n"
      s.http_unhandled_exceptions_total;
    (match s.pool with
    | None -> ()
    | Some p ->
        add
          "# HELP camavel_db_pool_max_size Configured maximum database \
           connections in Pool.t.\n";
        add "# TYPE camavel_db_pool_max_size gauge\n";
        add "camavel_db_pool_max_size %d\n" p.max_size;
        add
          "# HELP camavel_db_pool_in_use Currently checked-out database \
           connections.\n";
        add "# TYPE camavel_db_pool_in_use gauge\n";
        add "camavel_db_pool_in_use %d\n" p.in_use;
        add
          "# HELP camavel_db_pool_idle Currently idle pooled database \
           connections.\n";
        add "# TYPE camavel_db_pool_idle gauge\n";
        add "camavel_db_pool_idle %d\n" p.idle;
        add
          "# HELP camavel_db_pool_saturation_ratio Ratio of in_use to max_size \
           connections (0.0 to 1.0).\n";
        add "# TYPE camavel_db_pool_saturation_ratio gauge\n";
        add "camavel_db_pool_saturation_ratio %.6f\n" p.saturation_ratio);
    add
      "# HELP camavel_db_queries_total Total SQL queries executed through \
       Camavel_db.\n";
    add "# TYPE camavel_db_queries_total counter\n";
    add "camavel_db_queries_total %d\n" s.db_queries_total;
    add
      "# HELP camavel_db_query_errors_total Failed SQL queries executed \
       through Camavel_db.\n";
    add "# TYPE camavel_db_query_errors_total counter\n";
    add "camavel_db_query_errors_total %d\n" s.db_query_errors_total;
    add
      "# HELP camavel_jobs_enqueued_total Durable jobs inserted via \
       Camavel_db.Jobs.enqueue.\n";
    add "# TYPE camavel_jobs_enqueued_total counter\n";
    add "camavel_jobs_enqueued_total %d\n" s.jobs_enqueued_total;
    add
      "# HELP camavel_jobs_in_flight Background jobs currently executing in \
       this process.\n";
    add "# TYPE camavel_jobs_in_flight gauge\n";
    add "camavel_jobs_in_flight %d\n" s.jobs_in_flight;
    add
      "# HELP camavel_jobs_processed_total Completed background job outcomes \
       by result.\n";
    add "# TYPE camavel_jobs_processed_total counter\n";
    add "camavel_jobs_processed_total{outcome=\"succeeded\"} %d\n"
      s.jobs_succeeded_total;
    add "camavel_jobs_processed_total{outcome=\"retried\"} %d\n"
      s.jobs_retried_total;
    add "camavel_jobs_processed_total{outcome=\"failed\"} %d\n"
      s.jobs_failed_total;
    (match s.queue with
    | None -> ()
    | Some q ->
        add
          "# HELP camavel_jobs_ready_depth Unleased jobs ready for immediate \
           execution.\n";
        add "# TYPE camavel_jobs_ready_depth gauge\n";
        add "camavel_jobs_ready_depth %d\n" q.ready_depth;
        add
          "# HELP camavel_jobs_oldest_lag_seconds Age in seconds of the oldest \
           ready unleased job.\n";
        add "# TYPE camavel_jobs_oldest_lag_seconds gauge\n";
        add "camavel_jobs_oldest_lag_seconds %.3f\n" q.oldest_lag_seconds);
    Buffer.contents buf
end

type t = {
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  started_at : float;
  redactor : Redactor.t;
  hooks : Hooks.t Atomic.t;
  hook_errors : int Atomic.t;
  http_requests_in_flight : int Atomic.t;
  http_requests_2xx : int Atomic.t;
  http_requests_3xx : int Atomic.t;
  http_requests_4xx : int Atomic.t;
  http_requests_5xx : int Atomic.t;
  http_duration_us : int Atomic.t;
  http_unhandled_exceptions : int Atomic.t;
  db_queries_total : int Atomic.t;
  db_query_errors_total : int Atomic.t;
  db_query_duration_us : int Atomic.t;
  jobs_enqueued_total : int Atomic.t;
  jobs_in_flight : int Atomic.t;
  jobs_succeeded_total : int Atomic.t;
  jobs_retried_total : int Atomic.t;
  jobs_failed_total : int Atomic.t;
  job_ctx_mu : Mutex.t;
  job_contexts : (int64, Camavel_db.Trace_context.t) Hashtbl.t;
}

let safe_now clock =
  try Eio.Time.now clock
  with Stdlib.Effect.Unhandled _ -> Unix.gettimeofday ()

let create ~clock ~config ?(hooks = Hooks.noop) () =
  {
    clock;
    started_at = safe_now clock;
    redactor = Redactor.create config;
    hooks = Atomic.make hooks;
    hook_errors = Atomic.make 0;
    http_requests_in_flight = Atomic.make 0;
    http_requests_2xx = Atomic.make 0;
    http_requests_3xx = Atomic.make 0;
    http_requests_4xx = Atomic.make 0;
    http_requests_5xx = Atomic.make 0;
    http_duration_us = Atomic.make 0;
    http_unhandled_exceptions = Atomic.make 0;
    db_queries_total = Atomic.make 0;
    db_query_errors_total = Atomic.make 0;
    db_query_duration_us = Atomic.make 0;
    jobs_enqueued_total = Atomic.make 0;
    jobs_in_flight = Atomic.make 0;
    jobs_succeeded_total = Atomic.make 0;
    jobs_retried_total = Atomic.make 0;
    jobs_failed_total = Atomic.make 0;
    job_ctx_mu = Mutex.create ();
    job_contexts = Hashtbl.create 64;
  }

let redactor t = t.redactor
let set_hooks t hooks = Atomic.set t.hooks hooks

let rec add_hooks t extra =
  let cur = Atomic.get t.hooks in
  let next = Hooks.compose cur extra in
  if not (Atomic.compare_and_set t.hooks cur next) then add_hooks t extra

let uptime_seconds t = Float.max 0.0 (safe_now t.clock -. t.started_at)

let record_unhandled_exception t ~error_ref:_ =
  Atomic.incr t.http_unhandled_exceptions

let invoke_hook t ~hook_name fn arg =
  try fn arg with
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | exn ->
      let count = Atomic.fetch_and_add t.hook_errors 1 + 1 in
      if count <= 5 || count mod 100 = 0 then
        Log.warn ~component:"telemetry.hooks" ~event:"telemetry.hook_exception"
          ~fields:
            [
              ("hook", `String hook_name);
              ("error", `String (Printexc.to_string exn));
              ("errorCount", `Int count);
            ]
          "User telemetry hook raised an exception"

let ms_to_us ms =
  if Float.is_finite ms && ms > 0.0 then Int.of_float (ms *. 1000.0) else 0

let install_process_hooks t =
  Camavel_db.Observer.set_telemetry_hook
    (Some
       (fun (ev : Camavel_db.Observer.telemetry_query_event) ->
         Atomic.incr t.db_queries_total;
         ignore
           (Atomic.fetch_and_add t.db_query_duration_us
              (ms_to_us ev.duration_ms));
         let succeeded =
           match ev.outcome with
           | Camavel_db.Observer.Succeeded -> true
           | Camavel_db.Observer.Failed _ ->
               Atomic.incr t.db_query_errors_total;
               false
           | Camavel_db.Observer.Cancelled -> false
         in
         let span : Hooks.db_span =
           {
             trace_id =
               Option.map
                 (fun (c : Camavel_db.Trace_context.t) -> c.trace_id)
                 ev.trace_context;
             span_id = Correlation_id.new_span_id ();
             parent_span_id =
               Option.map
                 (fun (c : Camavel_db.Trace_context.t) -> c.span_id)
                 ev.trace_context;
             sampled =
               Option.fold ~none:true
                 ~some:(fun (c : Camavel_db.Trace_context.t) -> c.sampled)
                 ev.trace_context;
             correlation_id =
               Option.fold ~none:"none"
                 ~some:(fun (c : Camavel_db.Trace_context.t) ->
                   c.correlation_id)
                 ev.trace_context;
             dialect = ev.dialect;
             query_name = ev.query_name;
             op = ev.op;
             in_transaction = ev.in_transaction;
             duration_ms = ev.duration_ms;
             succeeded;
           }
         in
         let hooks = Atomic.get t.hooks in
         invoke_hook t ~hook_name:"on_db_query" hooks.on_db_query span;
         let base_fields =
           [
             ("queryName", `String ev.query_name);
             ("op", `String ev.op);
             ("dialect", `String (Camavel_db.Dialect.to_string ev.dialect));
             ("inTransaction", `Bool ev.in_transaction);
           ]
           @
           match ev.tx_id with
           | Some id -> [ ("txId", `Intlit (Int64.to_string id)) ]
           | None -> []
         in
         match ev.outcome with
         | Camavel_db.Observer.Succeeded ->
             Log.debug ~component:"db.query" ~event:"db.query.completed"
               ~duration_ms:ev.duration_ms ~fields:base_fields
               (Printf.sprintf "SQL %s (%s)" ev.query_name ev.op)
         | Camavel_db.Observer.Failed reason ->
             Log.warn ~component:"db.query" ~event:"db.query.failed"
               ~duration_ms:ev.duration_ms
               ~fields:(base_fields @ [ ("error", `String reason) ])
               (Printf.sprintf "SQL %s failed" ev.query_name)
         | Camavel_db.Observer.Cancelled ->
             Log.warn ~component:"db.query" ~event:"db.query.cancelled"
               ~duration_ms:ev.duration_ms ~fields:base_fields
               (Printf.sprintf "SQL %s cancelled" ev.query_name)));
  Camavel_db.Jobs.set_enqueue_hook
    (Some
       (fun (ev : Camavel_db.Jobs.enqueue_event) ->
         Atomic.incr t.jobs_enqueued_total;
         let trace_id, parent_span_id, sampled, correlation_id =
           match ev.trace_context with
           | Some ctx ->
               (ctx.trace_id, Some ctx.span_id, ctx.sampled, ctx.correlation_id)
           | None -> (Correlation_id.new_trace_id (), None, true, "none")
         in
         let span : Hooks.job_span =
           {
             trace_id;
             span_id = Correlation_id.new_span_id ();
             parent_span_id;
             sampled;
             correlation_id;
             worker_id = None;
             job_id = ev.job_id;
             queue = ev.queue;
             job_name = ev.job_name;
             attempt = 0;
             duration_ms = None;
             stage = Hooks.Enqueued;
           }
         in
         let hooks = Atomic.get t.hooks in
         invoke_hook t ~hook_name:"on_job_lifecycle" hooks.on_job_lifecycle span;
         Log.info ~component:"jobs.queue" ~event:"job.enqueued"
           ~fields:
             [
               ("jobId", `Intlit (Int64.to_string ev.job_id));
               ("queue", `String ev.queue);
               ("jobName", `String ev.job_name);
               ("payloadVersion", `Int ev.payload_version);
             ]
           (Printf.sprintf "Enqueued job %s (#%Ld) on queue %s" ev.job_name
              ev.job_id ev.queue)))

let metrics_snapshot ?pool ?(include_queue_lag = false)
    ?(queue_lag_timeout_s = 1.0) t : Metrics.snapshot =
  let pool_snap =
    Option.map
      (fun p ->
        let st = Camavel_db.Pool.stats p in
        let sat =
          if st.max_size <= 0 then 0.0
          else
            Float.min 1.0
              (Float.max 0.0
                 (float_of_int st.in_use /. float_of_int st.max_size))
        in
        {
          Metrics.dialect = Camavel_db.Dialect.to_string st.dialect;
          max_size = st.max_size;
          in_use = st.in_use;
          idle = st.idle;
          active_txs = st.active_txs;
          poisoned_total = st.poisoned_total;
          saturation_ratio = sat;
        })
      pool
  in
  let queue_snap =
    match (pool, include_queue_lag) with
    | Some p, true -> (
        match
          Camavel_db.Jobs.queue_lag_stats ~timeout_s:queue_lag_timeout_s p
        with
        | Ok lag ->
            Some
              {
                Metrics.ready_depth = lag.ready_depth;
                oldest_lag_seconds = lag.oldest_lag_s;
              }
        | Error _ -> None)
    | _ -> None
  in
  {
    Metrics.uptime_seconds = uptime_seconds t;
    http_requests_in_flight = Atomic.get t.http_requests_in_flight;
    http_requests_2xx_total = Atomic.get t.http_requests_2xx;
    http_requests_3xx_total = Atomic.get t.http_requests_3xx;
    http_requests_4xx_total = Atomic.get t.http_requests_4xx;
    http_requests_5xx_total = Atomic.get t.http_requests_5xx;
    http_request_duration_ms_total =
      float_of_int (Atomic.get t.http_duration_us) /. 1000.0;
    http_unhandled_exceptions_total = Atomic.get t.http_unhandled_exceptions;
    db_queries_total = Atomic.get t.db_queries_total;
    db_query_errors_total = Atomic.get t.db_query_errors_total;
    db_query_duration_ms_total =
      float_of_int (Atomic.get t.db_query_duration_us) /. 1000.0;
    jobs_enqueued_total = Atomic.get t.jobs_enqueued_total;
    jobs_in_flight = Atomic.get t.jobs_in_flight;
    jobs_succeeded_total = Atomic.get t.jobs_succeeded_total;
    jobs_retried_total = Atomic.get t.jobs_retried_total;
    jobs_failed_total = Atomic.get t.jobs_failed_total;
    pool = pool_snap;
    queue = queue_snap;
  }

let http_middleware ?(log_probes = false) t next req =
  let request_id = Camavel_http.Request.header req Correlation_id.header_name in
  let traceparent =
    Camavel_http.Request.header req Correlation_id.traceparent_header_name
  in
  let ctx = Correlation_id.of_incoming_headers ~request_id ~traceparent () in
  let t0 = safe_now t.clock in
  Atomic.incr t.http_requests_in_flight;
  let resp =
    Fun.protect
      ~finally:(fun () -> Atomic.decr t.http_requests_in_flight)
      (fun () -> Correlation_id.with_trace_context ctx (fun () -> next req))
  in
  let resp =
    Camavel_http.Response.with_header Correlation_id.header_name
      ctx.correlation_id resp
  in
  let duration_ms = Float.max 0.0 ((safe_now t.clock -. t0) *. 1000.0) in
  let status = Camavel_http.Response.status resp in
  if status >= 200 && status < 300 then Atomic.incr t.http_requests_2xx
  else if status >= 300 && status < 400 then Atomic.incr t.http_requests_3xx
  else if status >= 400 && status < 500 then Atomic.incr t.http_requests_4xx
  else if status >= 500 then Atomic.incr t.http_requests_5xx;
  ignore (Atomic.fetch_and_add t.http_duration_us (ms_to_us duration_ms));
  let meth = Camavel_http.Method.to_string (Camavel_http.Request.meth req) in
  let path = Camavel_http.Request.path req in
  let error_ref = Camavel_http.Response.header resp "X-Error-Ref" in
  let span : Hooks.http_span =
    {
      trace_id = ctx.trace_id;
      span_id = ctx.span_id;
      parent_span_id = ctx.parent_span_id;
      sampled = ctx.sampled;
      correlation_id = ctx.correlation_id;
      meth;
      path;
      status;
      duration_ms;
      error_ref;
    }
  in
  let hooks = Atomic.get t.hooks in
  invoke_hook t ~hook_name:"on_http_request" hooks.on_http_request span;
  let is_probe = String.equal path "/healthz" || String.equal path "/readyz" in
  Correlation_id.with_trace_context ctx (fun () ->
      let fields =
        [
          ("method", `String meth);
          ("path", `String path);
          ("status", `Int status);
        ]
      in
      let msg = Printf.sprintf "%s %s -> %d" meth path status in
      if is_probe && (not log_probes) && status < 500 then
        Log.debug ~component:"http.server" ~event:"http.request.completed"
          ~duration_ms ~fields msg
      else
        Log.info ~component:"http.server" ~event:"http.request.completed"
          ~duration_ms ~fields msg);
  resp

let store_job_ctx t job_id ctx =
  Mutex.lock t.job_ctx_mu;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock t.job_ctx_mu)
    (fun () ->
      if Hashtbl.length t.job_contexts > 4096 then Hashtbl.clear t.job_contexts;
      Hashtbl.replace t.job_contexts job_id ctx)

let take_job_ctx t job_id =
  Mutex.lock t.job_ctx_mu;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock t.job_ctx_mu)
    (fun () ->
      let v = Hashtbl.find_opt t.job_contexts job_id in
      Hashtbl.remove t.job_contexts job_id;
      v)

let worker_around_handler t (record : Camavel_db.Jobs.job_record) run =
  let child_span_id = Correlation_id.new_span_id () in
  let ctx =
    match
      Camavel_db.Trace_context.extract_from_payload_string record.payload_json
    with
    | Some parent ->
        {
          Camavel_db.Trace_context.correlation_id = parent.correlation_id;
          trace_id = parent.trace_id;
          span_id = child_span_id;
          parent_span_id = parent.parent_span_id;
          sampled = parent.sampled;
        }
    | None ->
        let tid = Correlation_id.new_trace_id () in
        {
          Camavel_db.Trace_context.correlation_id = tid;
          trace_id = tid;
          span_id = child_span_id;
          parent_span_id = None;
          sampled = true;
        }
  in
  store_job_ctx t record.id ctx;
  let claimed_span : Hooks.job_span =
    {
      trace_id = ctx.trace_id;
      span_id = ctx.span_id;
      parent_span_id = ctx.parent_span_id;
      sampled = ctx.sampled;
      correlation_id = ctx.correlation_id;
      worker_id = record.leased_by;
      job_id = record.id;
      queue = record.queue;
      job_name = record.job_name;
      attempt = record.attempts;
      duration_ms = None;
      stage = Hooks.Claimed;
    }
  in
  let hooks = Atomic.get t.hooks in
  invoke_hook t ~hook_name:"on_job_lifecycle" hooks.on_job_lifecycle
    claimed_span;
  Atomic.incr t.jobs_in_flight;
  Fun.protect
    ~finally:(fun () -> Atomic.decr t.jobs_in_flight)
    (fun () ->
      Correlation_id.with_trace_context ctx (fun () ->
          Log.info ~component:"jobs.worker" ~event:"job.claimed"
            ~fields:
              [
                ("jobId", `Intlit (Int64.to_string record.id));
                ("queue", `String record.queue);
                ("jobName", `String record.job_name);
                ("attempt", `Int record.attempts);
              ]
            (Printf.sprintf "Claimed job %s (#%Ld)" record.job_name record.id);
          run ()))

let worker_on_job_event t (ev : Camavel_db.Worker.job_event) =
  let ctx =
    match take_job_ctx t ev.job_id with
    | Some c -> c
    | None -> (
        match Camavel_db.Trace_context.current () with
        | Some c -> c
        | None ->
            let tid = Correlation_id.new_trace_id () in
            {
              Camavel_db.Trace_context.correlation_id = tid;
              trace_id = tid;
              span_id = Correlation_id.new_span_id ();
              parent_span_id = None;
              sampled = true;
            })
  in
  let stage, event_name, log_level, extra_fields =
    match ev.outcome with
    | Camavel_db.Worker.Succeeded ->
        Atomic.incr t.jobs_succeeded_total;
        (Hooks.Succeeded, "job.succeeded", Logs.Info, [])
    | Camavel_db.Worker.Retried { delay_s; error } ->
        Atomic.incr t.jobs_retried_total;
        ( Hooks.Retried { delay_s; error },
          "job.retried",
          Logs.Warning,
          [ ("delaySeconds", `Float delay_s); ("error", `String error) ] )
    | Camavel_db.Worker.Archived_exhausted { error; _ } ->
        Atomic.incr t.jobs_failed_total;
        ( Hooks.Failed_archived { poison = false; error },
          "job.failed",
          Logs.Error,
          [ ("poison", `Bool false); ("error", `String error) ] )
    | Camavel_db.Worker.Archived_poison { error; _ } ->
        Atomic.incr t.jobs_failed_total;
        ( Hooks.Failed_archived { poison = true; error },
          "job.failed",
          Logs.Error,
          [ ("poison", `Bool true); ("error", `String error) ] )
    | Camavel_db.Worker.Lease_lost ->
        (Hooks.Lease_lost, "job.lease_lost", Logs.Warning, [])
    | Camavel_db.Worker.Released_on_shutdown ->
        (Hooks.Released_on_shutdown, "job.released_on_shutdown", Logs.Info, [])
  in
  let span : Hooks.job_span =
    {
      trace_id = ctx.trace_id;
      span_id = ctx.span_id;
      parent_span_id = ctx.parent_span_id;
      sampled = ctx.sampled;
      correlation_id = ctx.correlation_id;
      worker_id = Some ev.worker_id;
      job_id = ev.job_id;
      queue = ev.queue;
      job_name = ev.job_name;
      attempt = ev.attempt;
      duration_ms = Some ev.duration_ms;
      stage;
    }
  in
  let hooks = Atomic.get t.hooks in
  invoke_hook t ~hook_name:"on_job_lifecycle" hooks.on_job_lifecycle span;
  Correlation_id.with_trace_context ctx (fun () ->
      let fields =
        [
          ("workerId", `String ev.worker_id);
          ("jobId", `Intlit (Int64.to_string ev.job_id));
          ("queue", `String ev.queue);
          ("jobName", `String ev.job_name);
          ("attempt", `Int ev.attempt);
          ("maxAttempts", `Int ev.max_attempts);
        ]
        @ extra_fields
      in
      Log.emit ~level:log_level ~component:"jobs.worker" ~event:event_name
        ~duration_ms:ev.duration_ms ~fields
        (Printf.sprintf "Job %s (#%Ld) %s" ev.job_name ev.job_id event_name))
