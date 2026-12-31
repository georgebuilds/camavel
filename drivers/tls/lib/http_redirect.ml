(* MIT License. Optional HTTP-to-HTTPS 308 Permanent Redirect handler. *)

let is_valid_host_chars s =
  let len = String.length s in
  if len = 0 || len > 253 then false
  else
    let ok = ref true in
    for i = 0 to len - 1 do
      match s.[i] with
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '-' -> ()
      | _ -> ok := false
    done;
    !ok && s.[0] <> '-' && s.[len - 1] <> '-' && s.[0] <> '.'

let is_valid_port_str p =
  let plen = String.length p in
  plen > 0 && plen <= 5
  && String.for_all (function '0' .. '9' -> true | _ -> false) p
  &&
  match int_of_string_opt p with
  | Some port -> port >= 1 && port <= 65535
  | None -> false

let extract_valid_host raw =
  let trimmed = String.trim raw in
  let len = String.length trimmed in
  if len = 0 then None
  else if trimmed.[0] = '[' then
    (* Bracketed IPv6 literal: [::1] or [::1]:8080 *)
    match String.index_opt trimmed ']' with
    | None -> None
    | Some close_idx ->
        let inside = String.sub trimmed 1 (close_idx - 1) in
        let rest = String.sub trimmed (close_idx + 1) (len - close_idx - 1) in
        let port_ok =
          rest = ""
          || String.length rest >= 2
             && rest.[0] = ':'
             && is_valid_port_str (String.sub rest 1 (String.length rest - 1))
        in
        let valid_v6 =
          String.length inside > 0
          && String.for_all
               (function
                 | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' | ':' | '.' -> true
                 | _ -> false)
               inside
        in
        if port_ok && valid_v6 then
          Some ("[" ^ String.lowercase_ascii inside ^ "]")
        else None
  else
    let host_part =
      match String.index_opt trimmed ':' with
      | None -> Some trimmed
      | Some colon ->
          let h = String.sub trimmed 0 colon in
          let p = String.sub trimmed (colon + 1) (len - colon - 1) in
          if is_valid_port_str p then Some h else None
    in
    match host_part with
    | Some h when is_valid_host_chars h -> Some (String.lowercase_ascii h)
    | _ -> None

let is_safe_target target =
  let len = String.length target in
  if len = 0 then false
  else if target.[0] <> '/' then false
  else if len >= 2 && target.[1] = '/' then false
  else
    let ok = ref true in
    for i = 0 to len - 1 do
      let c = Char.code target.[i] in
      if c < 0x21 || c >= 0x7f then ok := false
    done;
    !ok

let build ~accept ?canonical_host ?allowed_hosts ~https_port () =
  if https_port < 1 || https_port > 65535 then
    invalid_arg
      (Printf.sprintf
         "Camavel_driver_tls.Http_redirect.make_handler: invalid https_port %d"
         https_port);
  let validated_canonical =
    match canonical_host with
    | None -> None
    | Some raw -> (
        match extract_valid_host raw with
        | Some h -> Some h
        | None ->
            invalid_arg
              (Printf.sprintf
                 "Camavel_driver_tls.Http_redirect.make_handler: invalid \
                  canonical_host %S"
                 raw))
  in
  let normalized_allowed =
    Option.map
      (List.map (fun h -> String.lowercase_ascii (String.trim h)))
      allowed_hosts
  in
  let port_suffix =
    if https_port = 443 then "" else Printf.sprintf ":%d" https_port
  in
  fun req ->
    let raw_target = Camavel_http.Request.raw_target req in
    if not (is_safe_target raw_target) then
      Camavel_http.Response.text Camavel_http.Status.bad_request
        "400 Bad Request: invalid redirect target"
    else
      let resolved_host =
        match validated_canonical with
        | Some h -> Some h
        | None -> (
            match Camavel_http.Request.header req "Host" with
            | None -> None
            | Some raw -> (
                match extract_valid_host raw with
                | None -> None
                | Some h -> (
                    match normalized_allowed with
                    | None -> if accept h then Some h else None
                    | Some allowed ->
                        if List.exists (String.equal h) allowed then Some h
                        else None)))
      in
      match resolved_host with
      | None ->
          Camavel_http.Response.text Camavel_http.Status.bad_request
            "400 Bad Request: missing or untrusted Host header"
      | Some host ->
          let location =
            Printf.sprintf "https://%s%s%s" host port_suffix raw_target
          in
          Camavel_http.Response.make
            ~headers:(Camavel_http.Headers.of_list [ ("Location", location) ])
            308 Camavel_http.Body.Empty

let make_handler = build ~accept:(fun _ -> true)

let for_server reloader ?canonical_host ~https_port () =
  build
    ~accept:(Cert_reloader.supports_host reloader)
    ?canonical_host ~https_port ()
