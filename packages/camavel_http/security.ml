(* MIT License. Browser security headers, conditional HSTS, and outbound secret-leak guard. *)

module Headers_policy = struct
  type frame_options = Deny | Sameorigin

  type t = {
    content_security_policy : string;
    frame_options : frame_options;
    referrer_policy : string;
    nosniff : bool;
    hsts_max_age_s : int;
    hsts_include_subdomains : bool;
    force_https_assumed : bool;
  }

  let production_csp =
    "default-src 'self'; base-uri 'self'; frame-ancestors 'none'; form-action \
     'self'; object-src 'none'; script-src 'self'; style-src 'self'; img-src \
     'self' data: blob:; font-src 'self'; connect-src 'self'"

  let ws_origin_of_http origin =
    let low = String.lowercase_ascii origin in
    if String.starts_with ~prefix:"https://" low then
      "wss://" ^ String.sub origin 8 (String.length origin - 8)
    else if String.starts_with ~prefix:"http://" low then
      "ws://" ^ String.sub origin 7 (String.length origin - 7)
    else origin

  let dev_csp ~vite_origin =
    let origin = String.trim vite_origin in
    let ws = ws_origin_of_http origin in
    Printf.sprintf
      "default-src 'self'; base-uri 'self'; frame-ancestors 'none'; \
       form-action 'self'; object-src 'none'; script-src 'self' %s; style-src \
       'self' 'unsafe-inline' %s; img-src 'self' data: blob:; font-src 'self'; \
       connect-src 'self' %s %s"
      origin origin origin ws

  let default ?csp_override ?dev_vite_origin ?(hsts_max_age_s = 31_536_000)
      ?(force_https_assumed = false) () =
    let content_security_policy =
      match csp_override with
      | Some custom when String.trim custom <> "" -> String.trim custom
      | _ -> (
          match dev_vite_origin with
          | Some origin when String.trim origin <> "" ->
              dev_csp ~vite_origin:origin
          | _ -> production_csp)
    in
    {
      content_security_policy;
      frame_options = Deny;
      referrer_policy = "strict-origin-when-cross-origin";
      nosniff = true;
      hsts_max_age_s = max 0 hsts_max_age_s;
      hsts_include_subdomains = true;
      force_https_assumed;
    }

  let set_if_absent name value resp =
    match Response.header resp name with
    | Some _ -> resp
    | None -> Response.with_header name value resp

  let is_immutable_static_path req =
    let path = Request.path req in
    String.starts_with ~prefix:"/build/" path

  let apply policy req resp =
    let frame_val =
      match policy.frame_options with
      | Deny -> "DENY"
      | Sameorigin -> "SAMEORIGIN"
    in
    let resp =
      resp
      |> set_if_absent "Content-Security-Policy" policy.content_security_policy
      |> (fun r ->
      if policy.nosniff then set_if_absent "X-Content-Type-Options" "nosniff" r
      else r)
      |> set_if_absent "Referrer-Policy" policy.referrer_policy
      |> set_if_absent "X-Frame-Options" frame_val
    in
    let resp =
      if
        policy.hsts_max_age_s > 0
        && (Trusted_proxy.is_https req || policy.force_https_assumed)
      then
        let hsts_val =
          if policy.hsts_include_subdomains then
            Printf.sprintf "max-age=%d; includeSubDomains" policy.hsts_max_age_s
          else Printf.sprintf "max-age=%d" policy.hsts_max_age_s
        in
        set_if_absent "Strict-Transport-Security" hsts_val resp
      else resp
    in
    let has_set_cookie =
      Headers.get_all (Response.headers resp) "Set-Cookie" <> []
    in
    let has_auth_context =
      Option.is_some (Request.header req "Cookie")
      || Option.is_some (Request.header req "Authorization")
    in
    let is_error_status = Response.status resp >= 400 in
    if
      (has_set_cookie || is_error_status
      || (has_auth_context && not (is_immutable_static_path req)))
      && Option.is_none (Response.header resp "Cache-Control")
    then Response.with_header "Cache-Control" "no-store, private" resp
    else resp
end

module Response_leak_guard = struct
  exception Secret_leak_detected of { marker : string }

  type t = (string * string) list

  let disabled = []

  let create ~sensitive_literals () =
    sensitive_literals
    |> List.filter (fun (_label, secret) -> String.length secret >= 8)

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

  let is_binary_content_type resp =
    match Response.header resp "Content-Type" with
    | None -> false
    | Some ct ->
        let low = String.lowercase_ascii (String.trim ct) in
        String.starts_with ~prefix:"image/" low
        && not (String.starts_with ~prefix:"image/svg" low)
        || String.starts_with ~prefix:"audio/" low
        || String.starts_with ~prefix:"video/" low
        || String.starts_with ~prefix:"font/" low
        || String.starts_with ~prefix:"application/octet-stream" low
        || String.starts_with ~prefix:"application/pdf" low
        || String.starts_with ~prefix:"application/zip" low

  let check_string entries text =
    List.iter
      (fun (marker, secret) ->
        if contains_substring ~haystack:text ~needle:secret then
          raise (Secret_leak_detected { marker }))
      entries

  let inspect_exn entries resp =
    match entries with
    | [] -> ()
    | _ -> (
        List.iter
          (fun (k, v) ->
            if not (String.equal (String.lowercase_ascii k) "set-cookie") then
              check_string entries v)
          (Headers.to_list (Response.headers resp));
        if not (is_binary_content_type resp) then
          match Response.body resp with
          | Body.String s -> check_string entries s
          | Body.Empty | Body.Stream _ -> ())
end

type config = {
  trusted_proxies : Trusted_proxy.t;
  headers : Headers_policy.t;
  default_max_body_bytes : int;
  leak_guard : Response_leak_guard.t;
}

let middleware cfg next req =
  let inner_handler =
    if cfg.default_max_body_bytes > 0 then fun r ->
      let capped_req =
        Request.with_max_body_bytes cfg.default_max_body_bytes r
      in
      try next capped_req
      with Request.Payload_too_large { max_bytes = limit; _ } ->
        Response.content_too_large_for_request ~max_bytes:limit r
    else next
  in
  let with_headers r =
    let resp = inner_handler r in
    let secured = Headers_policy.apply cfg.headers r resp in
    Response_leak_guard.inspect_exn cfg.leak_guard secured;
    secured
  in
  Trusted_proxy.middleware cfg.trusted_proxies with_headers req
