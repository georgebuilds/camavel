(* MIT License. Defense-in-depth CSRF verification (Sec-Fetch-Site, Origin/Referer, SHA-256 Eqaf). *)

type token = string
type policy = Enforce | Exempt_stateless

type error =
  [ `Missing_token
  | `Invalid_token
  | `Origin_mismatch of string
  | `Cross_site_fetch ]

let form_field_name = "_csrf"
let header_name = "X-CSRF-Token"
let xsrf_header_name = "X-XSRF-Token"
let xsrf_cookie_name = "XSRF-TOKEN"

let token s =
  Session.touch s;
  Session.csrf_secret s

let token_to_string t = t

let xsrf_cookie_header ~secure session =
  let tok = Uri.pct_encode (Session.csrf_secret session) in
  let sec = if secure then "; Secure" else "" in
  Printf.sprintf "%s=%s; Path=/; SameSite=Lax%s" xsrf_cookie_name tok sec

let is_safe_method (m : Method.t) = not (Method.is_state_changing m)

let has_invalid_origin_chars s =
  let len = String.length s in
  let rec loop i =
    if i >= len then false
    else
      let c = Char.code s.[i] in
      if c <= 0x20 || c >= 0x7f then true else loop (i + 1)
  in
  loop 0

let extract_origin ~allow_path raw =
  let trimmed = String.trim raw in
  if
    trimmed = ""
    || String.equal (String.lowercase_ascii trimmed) "null"
    || has_invalid_origin_chars trimmed
  then None
  else
    let u = Uri.of_string trimmed in
    match (Uri.scheme u, Uri.host u) with
    | Some scheme, Some host ->
        let sch = String.lowercase_ascii scheme in
        let h = String.lowercase_ascii host in
        if
          (sch <> "http" && sch <> "https")
          || h = ""
          || Option.is_some (Uri.user u)
          || Option.is_some (Uri.password u)
        then None
        else if
          (not allow_path)
          && (Uri.path u <> ""
             || Uri.query u <> []
             || Option.is_some (Uri.fragment u))
        then None
        else
          let port_part =
            match Uri.port u with
            | None -> ""
            | Some 80 when sch = "http" -> ""
            | Some 443 when sch = "https" -> ""
            | Some p -> Printf.sprintf ":%d" p
          in
          Some (Printf.sprintf "%s://%s%s" sch h port_part)
    | _ -> None

let normalize_origin raw = extract_origin ~allow_path:false raw

let check_origin ~allowed_origins ~sec_fetch_site req =
  let normalized_allowed = List.filter_map normalize_origin allowed_origins in
  match Request.header req "Origin" with
  | Some raw -> (
      let trimmed = String.trim raw in
      if String.equal (String.lowercase_ascii trimmed) "null" then
        Error (`Origin_mismatch "null")
      else
        match normalize_origin trimmed with
        | Some norm when List.exists (String.equal norm) normalized_allowed ->
            Ok ()
        | _ -> Error (`Origin_mismatch trimmed))
  | None -> (
      match Request.header req "Referer" with
      | Some ref_raw -> (
          let trimmed = String.trim ref_raw in
          match extract_origin ~allow_path:true trimmed with
          | Some norm when List.exists (String.equal norm) normalized_allowed ->
              Ok ()
          | _ -> Error (`Origin_mismatch trimmed))
      | None ->
          if Option.equal String.equal sec_fetch_site (Some "same-site") then
            Error (`Origin_mismatch "same-site")
          else Ok ())

let constant_time_equal a b =
  let ha = Digestif.SHA256.(digest_string a |> to_raw_string) in
  let hb = Digestif.SHA256.(digest_string b |> to_raw_string) in
  Eqaf.equal ha hb

let verify ~allowed_origins ~session ?(policy = Enforce) ?form_token req =
  match policy with
  | Exempt_stateless -> Ok ()
  | Enforce -> (
      if is_safe_method (Request.meth req) then Ok ()
      else
        let sec_fetch_site =
          Option.map
            (fun s -> String.lowercase_ascii (String.trim s))
            (Request.header req "Sec-Fetch-Site")
        in
        match sec_fetch_site with
        | Some "cross-site" -> Error `Cross_site_fetch
        | _ -> (
            match check_origin ~allowed_origins ~sec_fetch_site req with
            | Error _ as err -> err
            | Ok () -> (
                let expected = Session.csrf_secret session in
                let provided =
                  match Request.header req header_name with
                  | Some t when String.trim t <> "" -> Some t
                  | _ -> (
                      match Request.header req xsrf_header_name with
                      | Some t when String.trim t <> "" ->
                          Some (Uri.pct_decode t)
                      | _ -> form_token)
                in
                match provided with
                | None | Some "" -> Error `Missing_token
                | Some candidate ->
                    let clen = String.length candidate in
                    if clen < 1 || clen > 256 then Error `Invalid_token
                    else if constant_time_equal expected candidate then Ok ()
                    else Error `Invalid_token)))

let contains_substring ~sub s =
  let sub_len = String.length sub in
  let s_len = String.length s in
  if sub_len = 0 then true
  else if sub_len > s_len then false
  else
    let rec loop i =
      if i + sub_len > s_len then false
      else if String.sub s i sub_len = sub then true
      else loop (i + 1)
    in
    loop 0

let wants_json req =
  let path = Request.path req in
  let is_api =
    String.equal path "/api" || String.starts_with ~prefix:"/api/" path
  in
  let is_inertia =
    match Request.header req "X-Inertia" with
    | Some v -> String.equal (String.lowercase_ascii (String.trim v)) "true"
    | None -> false
  in
  let accepts_json =
    match Request.header req "Accept" with
    | Some v ->
        contains_substring ~sub:"application/json" (String.lowercase_ascii v)
    | None -> false
  in
  is_api || is_inertia || accepts_json

let html_escape s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (function
      | '&' -> Buffer.add_string buf "&amp;"
      | '<' -> Buffer.add_string buf "&lt;"
      | '>' -> Buffer.add_string buf "&gt;"
      | '"' -> Buffer.add_string buf "&quot;"
      | '\'' -> Buffer.add_string buf "&#39;"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let reason_and_message = function
  | `Missing_token -> ("missing_token", "CSRF token is missing.")
  | `Invalid_token -> ("invalid_token", "CSRF token mismatch.")
  | `Origin_mismatch origin ->
      ( "origin_mismatch",
        Printf.sprintf "Request origin %S is not in ALLOWED_ORIGINS." origin )
  | `Cross_site_fetch ->
      ( "cross_site_fetch",
        "Cross-site fetch request blocked by CSRF protection." )

let error_response req err =
  let reason, message = reason_and_message err in
  let resp =
    if wants_json req then
      Response.json Status.csrf_mismatch
        (`Assoc
           [
             ("error", `String "csrf_mismatch");
             ("reason", `String reason);
             ("message", `String message);
           ])
    else
      let body =
        Printf.sprintf
          "<!DOCTYPE html><html lang=\"en\"><head><meta \
           charset=\"utf-8\"><title>419 Page \
           Expired</title></head><body><h1>419 Page \
           Expired</h1><p>%s</p></body></html>"
          (html_escape message)
      in
      Response.html Status.csrf_mismatch body
  in
  resp |> Response.with_header "Cache-Control" "no-store, private"

let pp_error fmt err =
  let _, message = reason_and_message err in
  Format.pp_print_string fmt message
