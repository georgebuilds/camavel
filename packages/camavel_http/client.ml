(* MIT License. First-class direct-style Eio outbound HTTP/1.1 client with
   deadlines, response body byte caps, Secret.t redaction, caller-supplied
   HTTPS transport, and deterministic Fake stubbing. *)

type https_wrapper =
  Uri.t ->
  [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t ->
  [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t

type multipart_part =
  | Field of { name : string; value : string }
  | File of {
      name : string;
      filename : string;
      content_type : string option;
      content : string;
    }

type response = { status : Status.t; headers : Headers.t; body : string }

type recorded_request = {
  meth : Method.t;
  url : string;
  headers : Headers.t;
  body : string;
}

type error =
  | Invalid_url of { url : string; reason : string }
  | Https_not_configured of { url : string }
  | Timeout of { url : string; timeout_s : float }
  | Response_too_large of {
      url : string;
      status : Status.t;
      max_bytes : int;
      observed_bytes : int;
    }
  | Transport_error of { url : string; reason : string }
  | Invalid_json of { url : string; status : Status.t; reason : string }

let pp_error fmt = function
  | Invalid_url { url; reason } ->
      Format.fprintf fmt "Invalid HTTP client URL %S: %s" url reason
  | Https_not_configured { url } ->
      Format.fprintf fmt
        "HTTPS transport not configured for %S (supply ~https, e.g. \
         Camavel_driver_tls.https_wrapper ())"
        url
  | Timeout { url; timeout_s } ->
      Format.fprintf fmt "HTTP request to %S timed out after %.2fs" url
        timeout_s
  | Response_too_large { url; status; max_bytes; observed_bytes } ->
      Format.fprintf fmt
        "HTTP %d response from %S exceeded max_response_bytes (%d > %d)" status
        url observed_bytes max_bytes
  | Transport_error { url; reason } ->
      Format.fprintf fmt "HTTP transport error for %S: %s" url reason
  | Invalid_json { url; status; reason } ->
      Format.fprintf fmt "Invalid JSON in HTTP %d response from %S: %s" status
        url reason

let error_to_string err = Format.asprintf "%a" pp_error err
let default_timeout_s = 30.0
let default_max_response_bytes = 10 * 1024 * 1024

let has_ctl_or_ws s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else
      let c = Char.code s.[i] in
      if c <= 0x20 || c >= 0x7f then true else loop (i + 1)
  in
  loop 0

let has_header_ctl s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else
      let c = Char.code s.[i] in
      if c = 0x00 || c = 0x0d || c = 0x0a || c = 0x7f || (c < 0x20 && c <> 0x09)
      then true
      else loop (i + 1)
  in
  loop 0

let hex_of_raw s =
  let hex = "0123456789abcdef" in
  let len = String.length s in
  let out = Bytes.create (len * 2) in
  for i = 0 to len - 1 do
    let b = Char.code s.[i] in
    Bytes.set out (i * 2) hex.[(b lsr 4) land 0x0f];
    Bytes.set out ((i * 2) + 1) hex.[b land 0x0f]
  done;
  Bytes.to_string out

let collect_secret_literals ?(extra = []) secrets =
  let acc = ref [] in
  let add s = if String.length s > 0 then acc := s :: !acc in
  List.iter add extra;
  List.iter
    (fun secret ->
      let raw = Secret.expose_for_crypto secret in
      if String.length raw > 0 then (
        add raw;
        let pct = Uri.pct_encode raw in
        if not (String.equal pct raw) then add pct;
        if String.length raw >= 6 then (
          add (Base64.encode_string raw);
          add
            (Base64.encode_string ~alphabet:Base64.uri_safe_alphabet ~pad:false
               raw);
          add
            (Base64.encode_string ~alphabet:Base64.uri_safe_alphabet ~pad:true
               raw))))
    secrets;
  !acc
  |> List.sort_uniq (fun a b ->
      match Int.compare (String.length b) (String.length a) with
      | 0 -> String.compare a b
      | c -> c)

let redact_with_literals literals s =
  match literals with
  | [] -> s
  | _ ->
      let slen = String.length s in
      if slen = 0 then s
      else
        let buf = Buffer.create slen in
        let rec find_match i = function
          | [] -> None
          | lit :: rest ->
              let llen = String.length lit in
              if i + llen <= slen && String.sub s i llen = lit then Some llen
              else find_match i rest
        in
        let rec loop i =
          if i >= slen then ()
          else
            match find_match i literals with
            | Some llen ->
                Buffer.add_string buf Secret.redacted;
                loop (i + llen)
            | None ->
                Buffer.add_char buf s.[i];
                loop (i + 1)
        in
        loop 0;
        Buffer.contents buf

let redact ~secrets s =
  let literals = collect_secret_literals secrets in
  redact_with_literals literals s

let is_sensitive_query_key k =
  match String.lowercase_ascii k with
  | "access_token" | "api_key" | "apikey" | "token" | "secret" | "password"
  | "client_secret" | "key" | "auth" | "authorization" ->
      true
  | _ -> false

let scrub_url_string ~literals raw_url =
  let extra = ref [] in
  let add_extra v =
    if String.length v > 0 then (
      extra := v :: !extra;
      let pct = Uri.pct_encode v in
      if not (String.equal pct v) then extra := pct :: !extra)
  in
  (try
     let u = Uri.of_string raw_url in
     Option.iter add_extra (Uri.password u);
     List.iter
       (fun (k, vals) ->
         if is_sensitive_query_key k then List.iter add_extra vals)
       (Uri.query u)
   with _ -> ());
  let combined =
    match !extra with
    | [] -> literals
    | more ->
        more @ literals
        |> List.sort_uniq (fun a b ->
            match Int.compare (String.length b) (String.length a) with
            | 0 -> String.compare a b
            | c -> c)
  in
  redact_with_literals combined raw_url

let scrub_error ~literals = function
  | Invalid_url { url; reason } ->
      Invalid_url
        {
          url = scrub_url_string ~literals url;
          reason = redact_with_literals literals reason;
        }
  | Https_not_configured { url } ->
      Https_not_configured { url = scrub_url_string ~literals url }
  | Timeout { url; timeout_s } ->
      Timeout { url = scrub_url_string ~literals url; timeout_s }
  | Response_too_large { url; status; max_bytes; observed_bytes } ->
      Response_too_large
        {
          url = scrub_url_string ~literals url;
          status;
          max_bytes;
          observed_bytes;
        }
  | Transport_error { url; reason } ->
      Transport_error
        {
          url = scrub_url_string ~literals url;
          reason = redact_with_literals literals reason;
        }
  | Invalid_json { url; status; reason } ->
      Invalid_json
        {
          url = scrub_url_string ~literals url;
          status;
          reason = redact_with_literals literals reason;
        }

let encode_form fields =
  Uri.encoded_of_query (List.map (fun (k, v) -> (k, [ v ])) fields)

let validate_boundary b =
  let len = String.length b in
  if len = 0 || len > 70 then
    invalid_arg
      "Camavel_http.Client.encode_multipart: boundary must be 1..70 bytes";
  for i = 0 to len - 1 do
    match b.[i] with
    | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' -> ()
    | _ ->
        invalid_arg
          "Camavel_http.Client.encode_multipart: boundary contains invalid \
           characters"
  done

let generate_boundary () =
  Rng_init.ensure ();
  "----CamavelBoundary" ^ hex_of_raw (Mirage_crypto_rng.generate 16)

let escape_quoted_param s =
  let len = String.length s in
  let buf = Buffer.create len in
  for i = 0 to len - 1 do
    match s.[i] with
    | '\\' -> Buffer.add_string buf "\\\\"
    | '"' -> Buffer.add_string buf "\\\""
    | '\r' | '\n' | '\x00' -> ()
    | c -> Buffer.add_char buf c
  done;
  Buffer.contents buf

let encode_multipart ?boundary parts =
  let boundary =
    match boundary with
    | Some b ->
        validate_boundary b;
        b
    | None -> generate_boundary ()
  in
  let buf = Buffer.create 1024 in
  List.iter
    (fun part ->
      Buffer.add_string buf "--";
      Buffer.add_string buf boundary;
      Buffer.add_string buf "\r\n";
      match part with
      | Field { name; value } ->
          Buffer.add_string buf
            (Printf.sprintf
               "Content-Disposition: form-data; name=\"%s\"\r\n\r\n"
               (escape_quoted_param name));
          Buffer.add_string buf value;
          Buffer.add_string buf "\r\n"
      | File { name; filename; content_type; content } ->
          Buffer.add_string buf
            (Printf.sprintf
               "Content-Disposition: form-data; name=\"%s\"; filename=\"%s\"\r\n"
               (escape_quoted_param name)
               (escape_quoted_param filename));
          (match content_type with
          | Some ct ->
              if has_header_ctl ct then
                invalid_arg
                  "Camavel_http.Client.encode_multipart: invalid control \
                   character in part content_type";
              Buffer.add_string buf (Printf.sprintf "Content-Type: %s\r\n" ct)
          | None -> ());
          Buffer.add_string buf "\r\n";
          Buffer.add_string buf content;
          Buffer.add_string buf "\r\n")
    parts;
  Buffer.add_string buf "--";
  Buffer.add_string buf boundary;
  Buffer.add_string buf "--\r\n";
  ( Printf.sprintf "multipart/form-data; boundary=%s" boundary,
    Buffer.contents buf )

let response_json ?(url = "") ?(redact_secrets = []) (resp : response) =
  let literals = collect_secret_literals redact_secrets in
  try Ok (Yojson.Safe.from_string resp.body)
  with exn ->
    Error
      (Invalid_json
         {
           url = scrub_url_string ~literals url;
           status = resp.status;
           reason = redact_with_literals literals (Printexc.to_string exn);
         })

let is_success (resp : response) = resp.status >= 200 && resp.status < 300

let validate_timeout ~fn_name timeout_s =
  if (not (Float.is_finite timeout_s)) || timeout_s <= 0.0 then
    invalid_arg
      (Printf.sprintf "%s: timeout_s must be a finite positive number" fn_name)

let validate_max_response_bytes ~fn_name max_bytes =
  if max_bytes < 0 then
    invalid_arg (Printf.sprintf "%s: max_response_bytes must be >= 0" fn_name)

let parse_absolute_http_uri raw =
  if String.length raw = 0 then Error "URL cannot be empty"
  else if has_ctl_or_ws raw then
    Error "URL contains whitespace or control characters"
  else
    let uri = Uri.of_string raw in
    match (Uri.scheme uri, Uri.host uri) with
    | Some sch, Some host when String.length host > 0 ->
        let sch_l = String.lowercase_ascii sch in
        if sch_l <> "http" && sch_l <> "https" then
          Error
            (Printf.sprintf "unsupported URL scheme %S (expected http or https)"
               sch)
        else Ok (uri, sch_l)
    | Some sch, _ ->
        Error (Printf.sprintf "URL with scheme %S is missing a valid host" sch)
    | None, _ -> Error "URL must include http:// or https:// scheme"

let parse_base_url ~fn_name raw =
  match parse_absolute_http_uri raw with
  | Ok (uri, _scheme) -> uri
  | Error reason ->
      invalid_arg (Printf.sprintf "%s: invalid base_url: %s" fn_name reason)

let strip_trailing_slash s =
  let len = String.length s in
  if len > 0 && s.[len - 1] = '/' then String.sub s 0 (len - 1) else s

let resolve_target ~base_url ~literals target =
  if String.length target = 0 then
    Error
      (Invalid_url
         {
           url = scrub_url_string ~literals target;
           reason = "URL cannot be empty";
         })
  else if has_ctl_or_ws target then
    Error
      (Invalid_url
         {
           url = scrub_url_string ~literals target;
           reason = "URL contains whitespace or control characters";
         })
  else
    let lower = String.lowercase_ascii target in
    if
      String.starts_with ~prefix:"http://" lower
      || String.starts_with ~prefix:"https://" lower
    then
      match parse_absolute_http_uri target with
      | Ok res -> Ok res
      | Error reason ->
          Error
            (Invalid_url { url = scrub_url_string ~literals target; reason })
    else if String.starts_with ~prefix:"/" target then
      match base_url with
      | None ->
          Error
            (Invalid_url
               {
                 url = scrub_url_string ~literals target;
                 reason = "relative path requires ~base_url on Client.make";
               })
      | Some base -> (
          let target_no_frag =
            match String.index_opt target '#' with
            | Some idx -> String.sub target 0 idx
            | None -> target
          in
          let rel_path, rel_query =
            match String.index_opt target_no_frag '?' with
            | Some idx ->
                ( String.sub target_no_frag 0 idx,
                  Some
                    (String.sub target_no_frag (idx + 1)
                       (String.length target_no_frag - idx - 1)) )
            | None -> (target_no_frag, None)
          in
          let base_path = strip_trailing_slash (Uri.path base) in
          let combined_path = base_path ^ rel_path in
          let combined = Uri.with_path base combined_path in
          let combined =
            match rel_query with
            | Some q -> Uri.with_query combined (Uri.query_of_encoded q)
            | None -> Uri.with_query combined []
          in
          let combined = Uri.with_fragment combined None in
          match parse_absolute_http_uri (Uri.to_string combined) with
          | Ok res -> Ok res
          | Error reason ->
              Error
                (Invalid_url
                   {
                     url = scrub_url_string ~literals (Uri.to_string combined);
                     reason;
                   }))
    else
      Error
        (Invalid_url
           {
             url = scrub_url_string ~literals target;
             reason =
               "URL must start with http://, https://, or / (with ~base_url)";
           })

let cohttp_method_of_method = function
  | Method.GET -> `GET
  | Method.POST -> `POST
  | Method.PUT -> `PUT
  | Method.PATCH -> `PATCH
  | Method.DELETE -> `DELETE
  | Method.HEAD -> `HEAD
  | Method.OPTIONS -> `OPTIONS
  | Method.QUERY -> `Other "QUERY"

let headers_of_cohttp hdrs =
  List.fold_left
    (fun acc (k, v) -> try Headers.add acc k v with Invalid_argument _ -> acc)
    Headers.empty (Http.Header.to_list hdrs)

let apply_auth_headers ~bearer_token ~basic_auth hdrs =
  let hdrs =
    match basic_auth with
    | None -> hdrs
    | Some (user, pass) ->
        let encoded =
          Base64.encode_string (user ^ ":" ^ Secret.expose_for_crypto pass)
        in
        Headers.set hdrs "Authorization" ("Basic " ^ encoded)
  in
  match bearer_token with
  | None -> hdrs
  | Some tok ->
      Headers.set hdrs "Authorization" ("Bearer " ^ Secret.expose_for_crypto tok)

let auth_secrets_and_literals ~bearer_token ~basic_auth ~secret_headers
    ~redact_secrets =
  let secrets = ref redact_secrets in
  let extras = ref [] in
  List.iter (fun (_, s) -> secrets := s :: !secrets) secret_headers;
  Option.iter (fun s -> secrets := s :: !secrets) bearer_token;
  Option.iter
    (fun (user, pass) ->
      secrets := pass :: !secrets;
      let encoded =
        Base64.encode_string (user ^ ":" ^ Secret.expose_for_crypto pass)
      in
      extras := encoded :: !extras)
    basic_auth;
  (!secrets, !extras)

type defaults = {
  base_url : Uri.t option;
  default_headers : Headers.t;
  secret_headers : (string * Secret.t) list;
  bearer_token : Secret.t option;
  basic_auth : (string * Secret.t) option;
  redact_secrets : Secret.t list;
  timeout_s : float;
  max_response_bytes : int;
}

type fake_stub_outcome = Respond of response | Fail of error | Raise of exn

type fake_rule = {
  meth : Method.t option;
  url_prefix : string option;
  url_exact : string option;
  handler : recorded_request -> fake_stub_outcome;
}

type fake_state = {
  mu : Mutex.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t option;
  strict : bool;
  defaults : defaults;
  mutable rules : fake_rule list;
  mutable recorded : recorded_request list;
}

type transport =
  | Live of {
      net : [ `Generic ] Eio.Net.ty Eio.Resource.t;
      clock : float Eio.Time.clock_ty Eio.Resource.t;
      https : https_wrapper option;
    }
  | Fake_transport of fake_state

type t = { transport : transport; defaults : defaults }

let build_defaults ~fn_name ?base_url ?(default_headers = [])
    ?(secret_headers = []) ?bearer_token ?basic_auth ?(redact_secrets = [])
    ?(timeout_s = default_timeout_s)
    ?(max_response_bytes = default_max_response_bytes) () =
  validate_timeout ~fn_name timeout_s;
  validate_max_response_bytes ~fn_name max_response_bytes;
  let base_url = Option.map (parse_base_url ~fn_name) base_url in
  let default_headers = Headers.of_list default_headers in
  List.iter
    (fun (k, s) ->
      ignore (Headers.set Headers.empty k (Secret.expose_for_crypto s)))
    secret_headers;
  ignore (apply_auth_headers ~bearer_token ~basic_auth Headers.empty);
  {
    base_url;
    default_headers;
    secret_headers;
    bearer_token;
    basic_auth;
    redact_secrets;
    timeout_s;
    max_response_bytes;
  }

let make ~net ~clock ?https ?base_url ?default_headers ?secret_headers
    ?bearer_token ?basic_auth ?redact_secrets ?timeout_s ?max_response_bytes ()
    =
  let defaults =
    build_defaults ~fn_name:"Camavel_http.Client.make" ?base_url
      ?default_headers ?secret_headers ?bearer_token ?basic_auth ?redact_secrets
      ?timeout_s ?max_response_bytes ()
  in
  let net = (net :> [ `Generic ] Eio.Net.ty Eio.Resource.t) in
  { transport = Live { net; clock; https }; defaults }

let read_body_capped ~url ~status ~max_bytes (source : Cohttp_eio.Body.t) =
  let chunk = Cstruct.create 16_384 in
  let buf = Buffer.create (min 4096 (max 0 max_bytes)) in
  let rec loop total =
    match Eio.Flow.single_read source chunk with
    | exception End_of_file -> Ok (Buffer.contents buf)
    | 0 -> loop total
    | n ->
        let next_total = total + n in
        if next_total > max_bytes then
          Error
            (Response_too_large
               { url; status; max_bytes; observed_bytes = next_total })
        else (
          Buffer.add_string buf (Cstruct.to_string ~off:0 ~len:n chunk);
          loop next_total)
  in
  loop 0

let same_origin a b =
  let origin uri =
    let scheme = Option.map String.lowercase_ascii (Uri.scheme uri) in
    let port =
      match (Uri.port uri, scheme) with
      | (Some _ as p), _ -> p
      | None, Some "https" -> Some 443
      | None, _ -> Some 80
    in
    (scheme, Option.map String.lowercase_ascii (Uri.host uri), port)
  in
  origin a = origin b

let credential_header_names =
  [ "Authorization"; "Proxy-Authorization"; "Cookie" ]

let merge_request_headers (d : defaults) ~uri ~headers ~secret_headers
    ~bearer_token ~basic_auth =
  let send_default_credentials =
    match d.base_url with None -> true | Some base -> same_origin base uri
  in
  let h =
    if send_default_credentials then
      let h =
        List.fold_left
          (fun acc (k, s) -> Headers.set acc k (Secret.expose_for_crypto s))
          d.default_headers d.secret_headers
      in
      apply_auth_headers ~bearer_token:d.bearer_token ~basic_auth:d.basic_auth h
    else List.fold_left Headers.remove d.default_headers credential_header_names
  in
  let h = List.fold_left (fun acc (k, v) -> Headers.set acc k v) h headers in
  let h =
    List.fold_left
      (fun acc (k, s) -> Headers.set acc k (Secret.expose_for_crypto s))
      h secret_headers
  in
  let h = apply_auth_headers ~bearer_token ~basic_auth h in
  h

let match_fake_rule (req : recorded_request) (rule : fake_rule) =
  let meth_ok = match rule.meth with None -> true | Some m -> m = req.meth in
  let exact_ok =
    match rule.url_exact with None -> true | Some u -> String.equal u req.url
  in
  let prefix_ok =
    match rule.url_prefix with
    | None -> true
    | Some p -> String.starts_with ~prefix:p req.url
  in
  meth_ok && exact_ok && prefix_ok

let find_matching_fake_rule state req =
  Mutex.lock state.mu;
  Fun.protect
    ~finally:(fun () -> Mutex.unlock state.mu)
    (fun () ->
      state.recorded <- req :: state.recorded;
      List.find_opt (match_fake_rule req) state.rules)

let dispatch_fake state ~timeout_s ~max_response_bytes ~literals ~safe_url
    (req : recorded_request) =
  let run_stub () =
    match find_matching_fake_rule state req with
    | None ->
        if state.strict then
          Error
            (Transport_error
               {
                 url = safe_url;
                 reason =
                   Printf.sprintf "No matching fake HTTP stub for %s %s"
                     (Method.to_string req.meth)
                     safe_url;
               })
        else Ok { status = Status.ok; headers = Headers.empty; body = "" }
    | Some rule -> (
        match rule.handler req with
        | Respond resp ->
            let observed = String.length resp.body in
            if observed > max_response_bytes then
              Error
                (Response_too_large
                   {
                     url = safe_url;
                     status = resp.status;
                     max_bytes = max_response_bytes;
                     observed_bytes = observed;
                   })
            else Ok resp
        | Fail err -> Error (scrub_error ~literals err)
        | Raise exn -> raise exn)
  in
  try
    match state.clock with
    | None -> run_stub ()
    | Some clock -> (
        match
          Eio.Time.with_timeout clock timeout_s (fun () -> Ok (run_stub ()))
        with
        | Ok res -> res
        | Error `Timeout -> Error (Timeout { url = safe_url; timeout_s }))
  with
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | exn ->
      Error
        (Transport_error
           {
             url = safe_url;
             reason = redact_with_literals literals (Printexc.to_string exn);
           })

let dispatch_live ~net ~clock ~https ~timeout_s ~max_response_bytes ~literals
    ~safe_url ~scheme ~uri ~meth ~headers ~body =
  if String.equal scheme "https" && Option.is_none https then
    Error (Https_not_configured { url = safe_url })
  else
    let hdrs_with_conn =
      match Headers.get headers "Connection" with
      | Some _ -> headers
      | None -> Headers.set headers "Connection" "close"
    in
    let cohttp_headers = Http.Header.of_list (Headers.to_list hdrs_with_conn) in
    let execute () =
      Eio.Switch.run @@ fun sw ->
      let client = Cohttp_eio.Client.make ~https net in
      match meth with
      | Method.HEAD ->
          let resp =
            Cohttp_eio.Client.head client ~sw ~headers:cohttp_headers uri
          in
          let status = Http.Status.to_int (Http.Response.status resp) in
          let resp_headers = headers_of_cohttp (Http.Response.headers resp) in
          Ok { status; headers = resp_headers; body = "" }
      | _ -> (
          let body_arg =
            if String.length body = 0 then None
            else Some (Cohttp_eio.Body.of_string body)
          in
          let resp, resp_body =
            Cohttp_eio.Client.call client ~sw ~headers:cohttp_headers
              ?body:body_arg ~chunked:false
              (cohttp_method_of_method meth)
              uri
          in
          let status = Http.Status.to_int (Http.Response.status resp) in
          let resp_headers = headers_of_cohttp (Http.Response.headers resp) in
          let declared_len_exceeded =
            match Headers.get resp_headers "Content-Length" with
            | Some cl_s -> (
                match int_of_string_opt (String.trim cl_s) with
                | Some cl when cl > max_response_bytes -> Some cl
                | _ -> None)
            | None -> None
          in
          match declared_len_exceeded with
          | Some observed_bytes ->
              Error
                (Response_too_large
                   {
                     url = safe_url;
                     status;
                     max_bytes = max_response_bytes;
                     observed_bytes;
                   })
          | None -> (
              match
                read_body_capped ~url:safe_url ~status
                  ~max_bytes:max_response_bytes resp_body
              with
              | Error _ as e -> e
              | Ok body_str ->
                  Ok { status; headers = resp_headers; body = body_str }))
    in
    try
      match
        Eio.Time.with_timeout clock timeout_s (fun () -> Ok (execute ()))
      with
      | Ok res -> res
      | Error `Timeout -> Error (Timeout { url = safe_url; timeout_s })
    with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | exn ->
        Error
          (Transport_error
             {
               url = safe_url;
               reason = redact_with_literals literals (Printexc.to_string exn);
             })

let request t ?(headers = []) ?(secret_headers = []) ?bearer_token ?basic_auth
    ?(redact_secrets = []) ?timeout_s ?max_response_bytes ?(body = "") meth
    target =
  let d = t.defaults in
  let timeout_s = Option.value timeout_s ~default:d.timeout_s in
  let max_response_bytes =
    Option.value max_response_bytes ~default:d.max_response_bytes
  in
  validate_timeout ~fn_name:"Camavel_http.Client.request" timeout_s;
  validate_max_response_bytes ~fn_name:"Camavel_http.Client.request"
    max_response_bytes;
  let def_secrets, def_extras =
    auth_secrets_and_literals ~bearer_token:d.bearer_token
      ~basic_auth:d.basic_auth ~secret_headers:d.secret_headers
      ~redact_secrets:d.redact_secrets
  in
  let req_secrets, req_extras =
    auth_secrets_and_literals ~bearer_token ~basic_auth ~secret_headers
      ~redact_secrets
  in
  let literals =
    collect_secret_literals ~extra:(def_extras @ req_extras)
      (def_secrets @ req_secrets)
  in
  match resolve_target ~base_url:d.base_url ~literals target with
  | Error _ as err -> err
  | Ok (uri, scheme) -> (
      let merged_headers =
        merge_request_headers d ~uri ~headers ~secret_headers ~bearer_token
          ~basic_auth
      in
      let full_url = Uri.to_string uri in
      let safe_url = scrub_url_string ~literals full_url in
      match t.transport with
      | Live { net; clock; https } ->
          dispatch_live ~net ~clock ~https ~timeout_s ~max_response_bytes
            ~literals ~safe_url ~scheme ~uri ~meth ~headers:merged_headers ~body
      | Fake_transport state ->
          let rec_req =
            { meth; url = full_url; headers = merged_headers; body }
          in
          dispatch_fake state ~timeout_s ~max_response_bytes ~literals ~safe_url
            rec_req)

let get t ?headers ?secret_headers ?bearer_token ?basic_auth ?redact_secrets
    ?timeout_s ?max_response_bytes url =
  request t ?headers ?secret_headers ?bearer_token ?basic_auth ?redact_secrets
    ?timeout_s ?max_response_bytes Method.GET url

let head t ?headers ?secret_headers ?bearer_token ?basic_auth ?redact_secrets
    ?timeout_s ?max_response_bytes url =
  request t ?headers ?secret_headers ?bearer_token ?basic_auth ?redact_secrets
    ?timeout_s ?max_response_bytes Method.HEAD url

let delete t ?headers ?secret_headers ?bearer_token ?basic_auth ?redact_secrets
    ?timeout_s ?max_response_bytes ?body url =
  request t ?headers ?secret_headers ?bearer_token ?basic_auth ?redact_secrets
    ?timeout_s ?max_response_bytes ?body Method.DELETE url

let has_header_name xs name =
  let target = String.lowercase_ascii name in
  List.exists (fun (k, _) -> String.equal (String.lowercase_ascii k) target) xs

let with_default_header xs name value =
  if has_header_name xs name then xs else (name, value) :: xs

let send_json meth t ?(headers = []) ?secret_headers ?bearer_token ?basic_auth
    ?redact_secrets ?timeout_s ?max_response_bytes url json =
  let payload = Yojson.Safe.to_string json in
  let headers =
    headers |> fun h ->
    with_default_header h "Accept" "application/json" |> fun h ->
    with_default_header h "Content-Type" "application/json"
  in
  request t ~headers ?secret_headers ?bearer_token ?basic_auth ?redact_secrets
    ?timeout_s ?max_response_bytes ~body:payload meth url

let post_json t ?headers ?secret_headers ?bearer_token ?basic_auth
    ?redact_secrets ?timeout_s ?max_response_bytes url json =
  send_json Method.POST t ?headers ?secret_headers ?bearer_token ?basic_auth
    ?redact_secrets ?timeout_s ?max_response_bytes url json

let put_json t ?headers ?secret_headers ?bearer_token ?basic_auth
    ?redact_secrets ?timeout_s ?max_response_bytes url json =
  send_json Method.PUT t ?headers ?secret_headers ?bearer_token ?basic_auth
    ?redact_secrets ?timeout_s ?max_response_bytes url json

let patch_json t ?headers ?secret_headers ?bearer_token ?basic_auth
    ?redact_secrets ?timeout_s ?max_response_bytes url json =
  send_json Method.PATCH t ?headers ?secret_headers ?bearer_token ?basic_auth
    ?redact_secrets ?timeout_s ?max_response_bytes url json

let post_form t ?(headers = []) ?secret_headers ?bearer_token ?basic_auth
    ?redact_secrets ?timeout_s ?max_response_bytes url fields =
  let payload = encode_form fields in
  let headers =
    with_default_header headers "Content-Type"
      "application/x-www-form-urlencoded"
  in
  request t ~headers ?secret_headers ?bearer_token ?basic_auth ?redact_secrets
    ?timeout_s ?max_response_bytes ~body:payload Method.POST url

let post_multipart t ?(headers = []) ?secret_headers ?bearer_token ?basic_auth
    ?redact_secrets ?timeout_s ?max_response_bytes ?boundary url parts =
  let content_type, payload = encode_multipart ?boundary parts in
  let headers = with_default_header headers "Content-Type" content_type in
  request t ~headers ?secret_headers ?bearer_token ?basic_auth ?redact_secrets
    ?timeout_s ?max_response_bytes ~body:payload Method.POST url

module Fake = struct
  type handle = fake_state

  type stub_outcome = fake_stub_outcome =
    | Respond of response
    | Fail of error
    | Raise of exn

  let response ?(status = Status.ok) ?(headers = []) body =
    { status; headers = Headers.of_list headers; body }

  let json_response ?(status = Status.ok) ?(headers = []) json =
    let headers =
      with_default_header headers "Content-Type" "application/json"
    in
    {
      status;
      headers = Headers.of_list headers;
      body = Yojson.Safe.to_string json;
    }

  let make ?clock ?base_url ?default_headers ?secret_headers ?bearer_token
      ?basic_auth ?redact_secrets ?timeout_s ?max_response_bytes
      ?(strict = true) () =
    let defaults =
      build_defaults ~fn_name:"Camavel_http.Client.Fake.make" ?base_url
        ?default_headers ?secret_headers ?bearer_token ?basic_auth
        ?redact_secrets ?timeout_s ?max_response_bytes ()
    in
    { mu = Mutex.create (); clock; strict; defaults; rules = []; recorded = [] }

  let client handle =
    { transport = Fake_transport handle; defaults = handle.defaults }

  let stub handle ?meth ?url_prefix ?url_exact handler =
    Mutex.lock handle.mu;
    Fun.protect
      ~finally:(fun () -> Mutex.unlock handle.mu)
      (fun () ->
        handle.rules <-
          handle.rules @ [ { meth; url_prefix; url_exact; handler } ])

  let stub_sequence handle ?meth ?url_prefix ?url_exact outcomes =
    match outcomes with
    | [] ->
        invalid_arg
          "Camavel_http.Client.Fake.stub_sequence: outcomes cannot be empty"
    | _ ->
        let remaining = ref outcomes in
        let seq_mu = Mutex.create () in
        stub handle ?meth ?url_prefix ?url_exact (fun _req ->
            Mutex.lock seq_mu;
            Fun.protect
              ~finally:(fun () -> Mutex.unlock seq_mu)
              (fun () ->
                match !remaining with
                | [ last ] -> last
                | next :: rest ->
                    remaining := rest;
                    next
                | [] -> assert false))

  let stub_json handle ?meth ?url_prefix ?url_exact ?status ?headers json =
    let resp = json_response ?status ?headers json in
    stub handle ?meth ?url_prefix ?url_exact (fun _req -> Respond resp)

  let stub_error handle ?meth ?url_prefix ?url_exact err =
    stub handle ?meth ?url_prefix ?url_exact (fun _req -> Fail err)

  let recorded handle =
    Mutex.lock handle.mu;
    Fun.protect
      ~finally:(fun () -> Mutex.unlock handle.mu)
      (fun () -> List.rev handle.recorded)

  let clear_recorded handle =
    Mutex.lock handle.mu;
    Fun.protect
      ~finally:(fun () -> Mutex.unlock handle.mu)
      (fun () -> handle.recorded <- [])

  let reset handle =
    Mutex.lock handle.mu;
    Fun.protect
      ~finally:(fun () -> Mutex.unlock handle.mu)
      (fun () ->
        handle.rules <- [];
        handle.recorded <- [])
end
