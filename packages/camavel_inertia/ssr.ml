(* MIT License. Opt-in external Node.js Inertia v3 SSR sidecar client. *)

type transport =
  | Http_loopback of { host : string; port : int; path : string }
  | Unix_socket of { socket_path : string; path : string }

type failure_reason =
  | Timeout of { timeout_ms : int }
  | Transport_error of string
  | Http_status of int
  | Response_too_large of { max_bytes : int }
  | Invalid_json of string
  | Malformed_body of string
  | Circuit_open

type circuit_state = Closed | Open | Half_open

type fallback_event = {
  reason : failure_reason;
  component : string;
  url : string;
  duration_ms : float;
  circuit_state : circuit_state;
}

type outcome =
  | Rendered of Root_view.ssr_payload
  | Skipped
  | Fallback of fallback_event

type cb_internal =
  | Cb_closed of { failures : int }
  | Cb_open of { open_until : float }
  | Cb_half_open of { open_until : float }

type dispatch_mode =
  | Network of {
      send_http :
        meth:string ->
        path:string ->
        body:string option ->
        max_bytes:int ->
        (int * string, failure_reason) result;
      render_path : string;
    }
  | Custom_dispatcher of (Yojson.Safe.t -> (int * string, string) result)

type config = {
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  timeout_ms : int;
  max_response_bytes : int;
  failure_threshold : int;
  cooldown_ms : int;
  exclude_prefixes : string list;
  on_fallback : (fallback_event -> unit) option;
  cb : cb_internal Atomic.t;
  mode : dispatch_mode;
}

let default_timeout_ms = 250
let default_max_response_bytes = 2_097_152

let reason_to_string = function
  | Timeout { timeout_ms } -> Printf.sprintf "timeout (%dms)" timeout_ms
  | Transport_error msg -> "transport_error: " ^ msg
  | Http_status code -> Printf.sprintf "http_status (%d)" code
  | Response_too_large { max_bytes } ->
      Printf.sprintf "response_too_large (> %d bytes)" max_bytes
  | Invalid_json msg -> "invalid_json: " ^ msg
  | Malformed_body msg -> "malformed_body: " ^ msg
  | Circuit_open -> "circuit_open"

let has_ctl_chars s =
  let found = ref false in
  String.iter
    (fun c ->
      let code = Char.code c in
      if code <= 0x1F || code = 0x7F then found := true)
    s;
  !found

let is_loopback_host host =
  match String.lowercase_ascii (String.trim host) with
  | "127.0.0.1" | "localhost" | "::1" | "[::1]" -> true
  | _ -> false

let parse_transport ?(allow_remote = false) raw =
  let trimmed = String.trim raw in
  if String.length trimmed = 0 then Error "SSR URL cannot be empty."
  else if has_ctl_chars trimmed then
    Error "SSR URL cannot contain control characters."
  else
    let lower = String.lowercase_ascii trimmed in
    if String.starts_with ~prefix:"https://" lower then
      Error
        "SSR sidecar URLs do not support https://; use loopback http:// or \
         unix://."
    else if String.starts_with ~prefix:"unix://" lower then
      let socket_path = String.sub trimmed 7 (String.length trimmed - 7) in
      if
        String.length socket_path = 0
        || socket_path.[0] <> '/'
        || String.equal (String.trim socket_path) "/"
      then
        Error
          "Unix-socket SSR URL must use an absolute path (for example, \
           unix:///tmp/inertia-ssr.sock)."
      else Ok (Unix_socket { socket_path; path = "/render" })
    else if String.starts_with ~prefix:"http://" lower then
      let u = Uri.of_string trimmed in
      if Option.is_some (Uri.user u) || Option.is_some (Uri.password u) then
        Error "SSR URL must not contain userinfo credentials."
      else
        match Uri.host u with
        | None | Some "" -> Error "SSR HTTP URL is missing a host."
        | Some host ->
            if (not allow_remote) && not (is_loopback_host host) then
              Error
                (Printf.sprintf
                   "SSR HTTP host %S is not a loopback address (127.0.0.1, \
                    localhost, or ::1)."
                   host)
            else
              let port_res =
                match Uri.port u with
                | Some p when p >= 1 && p <= 65535 -> Ok p
                | Some p ->
                    Error (Printf.sprintf "SSR HTTP port %d is out of range." p)
                | None -> Ok 13714
              in
              Result.map
                (fun port ->
                  let raw_path = Uri.path u in
                  let path =
                    if raw_path = "" || raw_path = "/" then "/render"
                    else if raw_path.[0] = '/' then raw_path
                    else "/" ^ raw_path
                  in
                  Http_loopback { host; port; path })
                port_res
    else
      Error
        "SSR URL must use loopback http:// or unix:// scheme (for example, \
         http://127.0.0.1:13714/render)."

(* Bounded HTTP/1.1 client over Eio stream socket *)

let max_header_bytes = 65_536

let parse_status_code line =
  let parts = String.split_on_char ' ' (String.trim line) in
  match parts with
  | proto :: code_str :: _
    when String.starts_with ~prefix:"HTTP/1." (String.uppercase_ascii proto)
    -> (
      match int_of_string_opt code_str with
      | Some code when code >= 100 && code <= 599 -> Ok code
      | _ -> Error ("Invalid HTTP status code: " ^ line))
  | _ -> Error ("Malformed HTTP status line: " ^ line)

let read_exact_bounded ~max_bytes reader n =
  if n > max_bytes then Error (Response_too_large { max_bytes })
  else
    try Ok (Eio.Buf_read.take n reader)
    with End_of_file -> Error (Transport_error "Unexpected EOF reading body")

let read_chunked_bounded ~max_bytes reader =
  let buf = Buffer.create 1024 in
  let total = ref 0 in
  let rec loop () =
    match Eio.Buf_read.line reader with
    | exception End_of_file ->
        Error (Transport_error "Unexpected EOF in chunked body")
    | size_line -> (
        let size_token =
          match String.index_opt size_line ';' with
          | Some idx -> String.sub size_line 0 idx
          | None -> size_line
        in
        let size_str = String.trim size_token in
        match int_of_string_opt ("0x" ^ size_str) with
        | None ->
            Error
              (Transport_error ("Invalid chunk size in response: " ^ size_line))
        | Some 0 ->
            (* Consume trailing headers until empty line *)
            let rec drain_trailers () =
              match Eio.Buf_read.line reader with
              | "" -> Ok (Buffer.contents buf)
              | _ -> drain_trailers ()
              | exception End_of_file -> Ok (Buffer.contents buf)
            in
            drain_trailers ()
        | Some chunk_len when chunk_len < 0 ->
            Error (Transport_error "Negative chunk length")
        | Some chunk_len ->
            if !total + chunk_len > max_bytes then
              Error (Response_too_large { max_bytes })
            else (
              total := !total + chunk_len;
              match Eio.Buf_read.take chunk_len reader with
              | exception End_of_file ->
                  Error (Transport_error "Truncated chunk payload")
              | chunk -> (
                  Buffer.add_string buf chunk;
                  match Eio.Buf_read.line reader with
                  | "" -> loop ()
                  | _ -> Error (Transport_error "Missing CRLF after chunk")
                  | exception End_of_file ->
                      Error (Transport_error "Unexpected EOF after chunk"))))
  in
  loop ()

let read_until_eof_bounded ~max_bytes reader =
  match Eio.Buf_read.take_all reader with
  | s ->
      if String.length s > max_bytes then
        Error (Response_too_large { max_bytes })
      else Ok s
  | exception Eio.Buf_read.Buffer_limit_exceeded ->
      Error (Response_too_large { max_bytes })

let perform_http_request ~net ~transport ~meth ~path ~body ~max_bytes =
  try
    Eio.Switch.run @@ fun sw ->
    let host_header, flow =
      match transport with
      | Unix_socket { socket_path; _ } ->
          let fl = Eio.Net.connect ~sw net (`Unix socket_path) in
          ("localhost", (fl :> [ `Close | `Flow | `R | `W ] Eio.Resource.t))
      | Http_loopback { host; port; _ } ->
          let ip =
            match String.lowercase_ascii (String.trim host) with
            | "127.0.0.1" | "localhost" -> Eio.Net.Ipaddr.V4.loopback
            | "::1" | "[::1]" -> Eio.Net.Ipaddr.V6.loopback
            | other -> (
                match
                  Eio.Net.getaddrinfo_stream ~service:(Int.to_string port) net
                    other
                with
                | `Tcp (resolved, _) :: _ -> resolved
                | _ ->
                    failwith
                      (Printf.sprintf "Unable to resolve SSR host %S" other))
          in
          let fl = Eio.Net.connect ~sw net (`Tcp (ip, port)) in
          let formatted_host =
            if String.contains host ':' && host.[0] <> '[' then
              Printf.sprintf "[%s]:%d" host port
            else Printf.sprintf "%s:%d" host port
          in
          (formatted_host, (fl :> [ `Close | `Flow | `R | `W ] Eio.Resource.t))
    in
    let req_buf = Buffer.create 256 in
    Buffer.add_string req_buf (Printf.sprintf "%s %s HTTP/1.1\r\n" meth path);
    Buffer.add_string req_buf (Printf.sprintf "Host: %s\r\n" host_header);
    Buffer.add_string req_buf "Accept: application/json\r\n";
    Buffer.add_string req_buf "Connection: close\r\n";
    (match body with
    | Some payload ->
        Buffer.add_string req_buf "Content-Type: application/json\r\n";
        Buffer.add_string req_buf
          (Printf.sprintf "Content-Length: %d\r\n\r\n" (String.length payload));
        Buffer.add_string req_buf payload
    | None -> Buffer.add_string req_buf "\r\n");
    Eio.Flow.copy_string (Buffer.contents req_buf) flow;
    let reader =
      Eio.Buf_read.of_flow ~initial_size:4096
        ~max_size:(max_bytes + max_header_bytes + 4096)
        flow
    in
    let status_line = Eio.Buf_read.line reader in
    match parse_status_code status_line with
    | Error msg -> Error (Transport_error msg)
    | Ok status -> (
        let content_length = ref None in
        let is_chunked = ref false in
        let header_bytes = ref (String.length status_line) in
        let rec read_headers () =
          let line = Eio.Buf_read.line reader in
          header_bytes := !header_bytes + String.length line + 2;
          if !header_bytes > max_header_bytes then
            Error (Transport_error "SSR response headers exceeded limit")
          else if line = "" then Ok ()
          else (
            (match String.index_opt line ':' with
            | Some idx ->
                let k =
                  String.lowercase_ascii (String.trim (String.sub line 0 idx))
                in
                let v =
                  String.trim
                    (String.sub line (idx + 1) (String.length line - idx - 1))
                in
                if String.equal k "content-length" then
                  content_length := int_of_string_opt v
                else if String.equal k "transfer-encoding" then
                  let low_v = String.lowercase_ascii v in
                  if
                    String.equal low_v "chunked"
                    || String.ends_with ~suffix:"chunked" low_v
                  then is_chunked := true
            | None -> ());
            read_headers ())
        in
        match read_headers () with
        | Error _ as err -> err
        | Ok () -> (
            let body_res =
              if !is_chunked then read_chunked_bounded ~max_bytes reader
              else
                match !content_length with
                | Some len when len >= 0 ->
                    read_exact_bounded ~max_bytes reader len
                | Some _ -> Error (Transport_error "Negative Content-Length")
                | None -> read_until_eof_bounded ~max_bytes reader
            in
            match body_res with
            | Ok body_str -> Ok (status, body_str)
            | Error _ as err -> err))
  with
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | Eio.Buf_read.Buffer_limit_exceeded ->
      Error (Response_too_large { max_bytes })
  | End_of_file -> Error (Transport_error "Connection closed prematurely")
  | exn -> Error (Transport_error (Printexc.to_string exn))

(* HTML sanitization for SSR body *)

let is_ascii_space = function ' ' | '\t' | '\n' | '\r' -> true | _ -> false

let find_ci_substr ~needle ~start haystack =
  let hlen = String.length haystack and nlen = String.length needle in
  let nl = String.lowercase_ascii needle in
  let rec scan i =
    if i + nlen > hlen then None
    else
      let rec cmp j =
        if j = nlen then true
        else if Char.lowercase_ascii haystack.[i + j] = nl.[j] then cmp (j + 1)
        else false
      in
      if cmp 0 then Some i else scan (i + 1)
  in
  if nlen = 0 then Some start else scan start

let find_tag_end s start =
  let len = String.length s in
  let rec loop i quote =
    if i >= len then None
    else
      let c = s.[i] in
      match quote with
      | Some q -> if c = q then loop (i + 1) None else loop (i + 1) (Some q)
      | None ->
          if c = '"' || c = '\'' then loop (i + 1) (Some c)
          else if c = '>' then Some i
          else loop (i + 1) None
  in
  loop start None

let tag_has_attr_value ~attr_name ~expected_value tag_str =
  let lower = String.lowercase_ascii tag_str in
  let name_l = String.lowercase_ascii attr_name in
  let dq = name_l ^ "=\"" in
  let sq = name_l ^ "='" in
  let check_quote pat quote_char =
    let plen = String.length pat in
    let tlen = String.length tag_str in
    let rec scan i =
      if i + plen > tlen then false
      else if
        (i = 0 || is_ascii_space tag_str.[i - 1])
        && String.sub lower i plen = pat
      then
        let val_start = i + plen in
        let rec find_close j =
          if j >= tlen then false
          else if tag_str.[j] = quote_char then
            let found = String.sub tag_str val_start (j - val_start) in
            String.equal found expected_value
          else find_close (j + 1)
        in
        if find_close val_start then true else scan (i + 1)
      else scan (i + 1)
    in
    scan 0
  in
  check_quote dq '"' || check_quote sq '\''

let tag_has_attr_prefix ~attr_name tag_str =
  let lower = String.lowercase_ascii tag_str in
  let pat = String.lowercase_ascii attr_name ^ "=" in
  let plen = String.length pat in
  let tlen = String.length lower in
  let rec scan i =
    if i + plen > tlen then false
    else if
      (i = 0 || is_ascii_space tag_str.[i - 1]) && String.sub lower i plen = pat
    then true
    else scan (i + 1)
  in
  scan 0

let find_script_tag ~start s =
  let len = String.length s in
  let rec scan pos =
    match find_ci_substr ~needle:"<script" ~start:pos s with
    | None -> None
    | Some idx ->
        let after = idx + 7 in
        if after < len && (is_ascii_space s.[after] || s.[after] = '>') then
          match find_tag_end s after with
          | None -> Some (idx, None)
          | Some gt -> Some (idx, Some gt)
        else scan (idx + 1)
  in
  scan start

let strip_one_matching_data_page_script ~app_id s =
  let rec scan pos =
    match find_script_tag ~start:pos s with
    | None -> Ok s
    | Some (_, None) -> Error "Unclosed <script> opening tag in SSR body."
    | Some (open_start, Some gt) ->
        let tag_header = String.sub s open_start (gt - open_start + 1) in
        if
          tag_has_attr_value ~attr_name:"data-page" ~expected_value:app_id
            tag_header
        then
          match find_ci_substr ~needle:"</script>" ~start:(gt + 1) s with
          | None -> Error "Unclosed data-page <script> tag in SSR body."
          | Some close_idx ->
              let after_close = close_idx + 9 in
              let before = String.sub s 0 open_start in
              let rest =
                String.sub s after_close (String.length s - after_close)
              in
              Ok (before ^ rest)
        else scan (gt + 1)
  in
  scan 0

let has_any_data_page_script s =
  let rec scan pos =
    match find_script_tag ~start:pos s with
    | None -> false
    | Some (_, None) -> true
    | Some (open_start, Some gt) ->
        let tag_header = String.sub s open_start (gt - open_start + 1) in
        if tag_has_attr_prefix ~attr_name:"data-page" tag_header then true
        else scan (gt + 1)
  in
  scan 0

let sanitize_ssr_body ~app_id raw =
  match strip_one_matching_data_page_script ~app_id raw with
  | Error _ as err -> err
  | Ok cleaned -> (
      if has_any_data_page_script cleaned then
        Error "SSR body contains duplicate or unexpected data-page script tag."
      else
        let trimmed = String.trim cleaned in
        let len = String.length trimmed in
        let lower_prefix =
          if len >= 4 then String.lowercase_ascii (String.sub trimmed 0 4)
          else ""
        in
        let lower_suffix =
          if len >= 6 then
            String.lowercase_ascii (String.sub trimmed (len - 6) 6)
          else ""
        in
        if
          (not (String.equal lower_prefix "<div"))
          || (len > 4 && not (is_ascii_space trimmed.[4] || trimmed.[4] = '>'))
        then Error "SSR body must begin with a root <div> element."
        else if not (String.equal lower_suffix "</div>") then
          Error "SSR body must end with a closing </div> element."
        else
          match find_tag_end trimmed 4 with
          | None -> Error "Unclosed root <div> opening tag in SSR body."
          | Some gt ->
              let open_tag = String.sub trimmed 0 (gt + 1) in
              if
                not
                  (tag_has_attr_value ~attr_name:"id" ~expected_value:app_id
                     open_tag)
              then
                Error
                  (Printf.sprintf
                     "SSR root <div> is missing expected id=%S attribute."
                     app_id)
              else Ok trimmed)

(* Atomic circuit breaker state machine *)

let read_circuit_state cfg =
  let now = Eio.Time.now cfg.clock in
  match Atomic.get cfg.cb with
  | Cb_closed _ -> Closed
  | Cb_open { open_until } -> if now >= open_until then Half_open else Open
  | Cb_half_open _ -> Half_open

let circuit_state = read_circuit_state

let rec try_acquire_cb cfg =
  let now = Eio.Time.now cfg.clock in
  let cur = Atomic.get cfg.cb in
  match cur with
  | Cb_closed _ -> `Ready
  | Cb_open { open_until } ->
      if now < open_until then `Blocked
      else
        let probe = Cb_half_open { open_until } in
        if Atomic.compare_and_set cfg.cb cur probe then `Probe (cur, probe)
        else try_acquire_cb cfg
  | Cb_half_open _ -> `Blocked

let record_success cfg = Atomic.set cfg.cb (Cb_closed { failures = 0 })

let rec record_failure cfg =
  let now = Eio.Time.now cfg.clock in
  let cur = Atomic.get cfg.cb in
  let next =
    match cur with
    | Cb_closed { failures } ->
        let count = failures + 1 in
        if count >= cfg.failure_threshold then
          Cb_open
            { open_until = now +. (float_of_int cfg.cooldown_ms /. 1000.0) }
        else Cb_closed { failures = count }
    | Cb_half_open _ | Cb_open _ ->
        Cb_open { open_until = now +. (float_of_int cfg.cooldown_ms /. 1000.0) }
  in
  if not (Atomic.compare_and_set cfg.cb cur next) then record_failure cfg

let make ~net ~clock ~transport ?(timeout_ms = default_timeout_ms)
    ?(max_response_bytes = default_max_response_bytes) ?(failure_threshold = 3)
    ?(cooldown_ms = 10_000) ?(exclude_prefixes = []) ?on_fallback () =
  let render_path =
    match transport with
    | Http_loopback { path; _ } -> path
    | Unix_socket { path; _ } -> path
  in
  let send_http ~meth ~path ~body ~max_bytes =
    perform_http_request ~net ~transport ~meth ~path ~body ~max_bytes
  in
  {
    clock;
    timeout_ms = max 1 timeout_ms;
    max_response_bytes = max 1024 max_response_bytes;
    failure_threshold = max 1 failure_threshold;
    cooldown_ms = max 1 cooldown_ms;
    exclude_prefixes;
    on_fallback;
    cb = Atomic.make (Cb_closed { failures = 0 });
    mode = Network { send_http; render_path };
  }

let make_with_dispatcher ~clock ?(timeout_ms = default_timeout_ms)
    ?(max_response_bytes = default_max_response_bytes) ?(failure_threshold = 3)
    ?(cooldown_ms = 10_000) ?(exclude_prefixes = []) ?on_fallback dispatcher =
  {
    clock;
    timeout_ms = max 1 timeout_ms;
    max_response_bytes = max 1024 max_response_bytes;
    failure_threshold = max 1 failure_threshold;
    cooldown_ms = max 1 cooldown_ms;
    exclude_prefixes;
    on_fallback;
    cb = Atomic.make (Cb_closed { failures = 0 });
    mode = Custom_dispatcher dispatcher;
  }

let parse_ssr_payload ~app_id body_str =
  match Yojson.Safe.from_string body_str with
  | exception Yojson.Json_error msg -> Error (Invalid_json msg)
  | `Assoc fields -> (
      match (List.assoc_opt "head" fields, List.assoc_opt "body" fields) with
      | Some (`List head_items), Some (`String raw_body) -> (
          let rec extract_heads acc = function
            | [] -> Ok (List.rev acc)
            | `String s :: rest -> extract_heads (s :: acc) rest
            | _ -> Error (Invalid_json "SSR head array must contain strings.")
          in
          match extract_heads [] head_items with
          | Error _ as err -> err
          | Ok head -> (
              match sanitize_ssr_body ~app_id raw_body with
              | Ok body_html -> Ok { Root_view.head; body_html }
              | Error msg -> Error (Malformed_body msg)))
      | _ ->
          Error
            (Invalid_json
               "SSR response JSON must contain string[] \"head\" and string \
                \"body\"."))
  | _ -> Error (Invalid_json "SSR response JSON must be an object.")

let emit_fallback cfg ~component ~url ~duration_ms reason =
  let ev =
    {
      reason;
      component;
      url;
      duration_ms;
      circuit_state = read_circuit_state cfg;
    }
  in
  Option.iter (fun cb -> cb ev) cfg.on_fallback;
  Fallback ev

let render_acquired cfg ~app_id ~component ~url page_json =
  let started = Eio.Time.now cfg.clock in
  let timeout_s = float_of_int cfg.timeout_ms /. 1000.0 in
  let call_res =
    match
      Eio.Time.with_timeout cfg.clock timeout_s (fun () ->
          match cfg.mode with
          | Network { send_http; render_path } ->
              let payload = Yojson.Safe.to_string page_json in
              Ok
                (send_http ~meth:"POST" ~path:render_path ~body:(Some payload)
                   ~max_bytes:cfg.max_response_bytes)
          | Custom_dispatcher fn -> (
              match fn page_json with
              | Ok (status, body) ->
                  if String.length body > cfg.max_response_bytes then
                    Ok
                      (Error
                         (Response_too_large
                            { max_bytes = cfg.max_response_bytes }))
                  else Ok (Ok (status, body))
              | Error msg -> Ok (Error (Transport_error msg))))
    with
    | Error `Timeout -> Error (Timeout { timeout_ms = cfg.timeout_ms })
    | Ok (Error reason) -> Error reason
    | Ok (Ok (status, body)) ->
        if status <> 200 then Error (Http_status status)
        else parse_ssr_payload ~app_id body
  in
  let duration_ms = (Eio.Time.now cfg.clock -. started) *. 1000.0 in
  match call_res with
  | Ok payload ->
      record_success cfg;
      Rendered payload
  | Error reason ->
      record_failure cfg;
      emit_fallback cfg ~component ~url ~duration_ms reason

let render cfg ~app_id ~component ~url page_json =
  if
    List.exists
      (fun pfx -> String.length pfx > 0 && String.starts_with ~prefix:pfx url)
      cfg.exclude_prefixes
  then Skipped
  else
    match try_acquire_cb cfg with
    | `Blocked ->
        emit_fallback cfg ~component ~url ~duration_ms:0.0 Circuit_open
    | `Ready -> render_acquired cfg ~app_id ~component ~url page_json
    | `Probe (previous, probe) ->
        Fun.protect
          ~finally:(fun () ->
            ignore (Atomic.compare_and_set cfg.cb probe previous))
          (fun () -> render_acquired cfg ~app_id ~component ~url page_json)

let health_check cfg =
  let timeout_s = float_of_int cfg.timeout_ms /. 1000.0 in
  match
    Eio.Time.with_timeout cfg.clock timeout_s (fun () ->
        match cfg.mode with
        | Network { send_http; _ } ->
            Ok
              (send_http ~meth:"GET" ~path:"/health" ~body:None
                 ~max_bytes:cfg.max_response_bytes)
        | Custom_dispatcher fn -> (
            match fn (`Assoc [ ("_health", `Bool true) ]) with
            | Ok (status, body) -> Ok (Ok (status, body))
            | Error msg -> Ok (Error (Transport_error msg))))
  with
  | Error `Timeout -> Error (Timeout { timeout_ms = cfg.timeout_ms })
  | Ok (Error reason) -> Error reason
  | Ok (Ok (status, body)) -> (
      if status <> 200 then Error (Http_status status)
      else
        match Yojson.Safe.from_string body with
        | exception Yojson.Json_error msg -> Error (Invalid_json msg)
        | `Assoc fields -> (
            match List.assoc_opt "status" fields with
            | Some (`String s) when String.equal (String.uppercase_ascii s) "OK"
              ->
                Ok ()
            | _ -> Error (Invalid_json "Expected {\"status\": \"OK\"}"))
        | _ -> Error (Invalid_json "Expected JSON object on /health"))
