type token = string

type error =
  [ `Missing_token
  | `Invalid_token
  | `Origin_mismatch of string
  | `Cross_site_fetch ]

let form_field_name = "_csrf"
let header_name = "X-CSRF-Token"
let xsrf_header_name = "X-XSRF-Token"
let xsrf_cookie_name = "XSRF-TOKEN"
let token s = Session.csrf_secret s
let token_to_string t = t

let xsrf_cookie_header ~secure session =
  let tok = Uri.pct_encode (Session.csrf_secret session) in
  let sec = if secure then "; Secure" else "" in
  Printf.sprintf "%s=%s; Path=/; SameSite=Lax%s" xsrf_cookie_name tok sec

let is_safe_method (m : Method.t) =
  match m with
  | GET | HEAD | OPTIONS -> true
  | POST | PUT | PATCH | DELETE -> false

let normalize_origin raw =
  let trimmed = String.trim raw in
  if trimmed = "" then None
  else
    let u = Uri.of_string trimmed in
    match (Uri.scheme u, Uri.host u) with
    | Some scheme, Some host ->
        let sch = String.lowercase_ascii scheme in
        let h = String.lowercase_ascii host in
        if (sch <> "http" && sch <> "https") || h = "" then None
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

let check_origin ~allowed_origins req =
  let normalized_allowed = List.filter_map normalize_origin allowed_origins in
  match Request.header req "Origin" with
  | Some raw -> (
      let trimmed = String.trim raw in
      if String.lowercase_ascii trimmed = "null" then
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
          match normalize_origin trimmed with
          | Some norm when List.exists (String.equal norm) normalized_allowed ->
              Ok ()
          | _ -> Error (`Origin_mismatch trimmed))
      | None -> Ok ())

let constant_time_equal a b =
  let ha = Digestif.SHA256.(digest_string a |> to_raw_string) in
  let hb = Digestif.SHA256.(digest_string b |> to_raw_string) in
  let eq_digest = Eqaf.equal ha hb in
  let eq_len = Int.equal (String.length a) (String.length b) in
  eq_digest && eq_len && Eqaf.equal a b

let verify ~allowed_origins ~session ?form_token req =
  if is_safe_method (Request.meth req) then Ok ()
  else
    match Request.header req "Sec-Fetch-Site" with
    | Some sfs when String.lowercase_ascii (String.trim sfs) = "cross-site" ->
        Error `Cross_site_fetch
    | _ -> (
        match check_origin ~allowed_origins req with
        | Error _ as err -> err
        | Ok () -> (
            let expected = Session.csrf_secret session in
            let provided =
              match Request.header req header_name with
              | Some t when String.trim t <> "" -> Some t
              | _ -> (
                  match Request.header req xsrf_header_name with
                  | Some t when String.trim t <> "" -> Some (Uri.pct_decode t)
                  | _ -> form_token)
            in
            match provided with
            | None | Some "" -> Error `Missing_token
            | Some candidate ->
                if constant_time_equal expected candidate then Ok ()
                else Error `Invalid_token))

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
  let is_inertia =
    match Request.header req "X-Inertia" with
    | Some v -> String.lowercase_ascii (String.trim v) = "true"
    | None -> false
  in
  let accepts_json =
    match Request.header req "Accept" with
    | Some v ->
        contains_substring ~sub:"application/json" (String.lowercase_ascii v)
    | None -> false
  in
  is_inertia || accepts_json

let reason_and_message = function
  | `Missing_token -> ("missing_token", "CSRF token is missing")
  | `Invalid_token -> ("invalid_token", "CSRF token mismatch")
  | `Origin_mismatch origin ->
      ( "origin_mismatch",
        Printf.sprintf "Request origin %S is not in ALLOWED_ORIGINS" origin )
  | `Cross_site_fetch ->
      ("cross_site_fetch", "Cross-site fetch request blocked by CSRF protection")

let error_response req err =
  let reason, message = reason_and_message err in
  if wants_json req then
    Response.json Status.csrf_mismatch
      (`Assoc
         [
           ("error", `String "csrf_mismatch");
           ("reason", `String reason);
           ("message", `String message);
         ])
  else
    Response.text Status.csrf_mismatch
      (Printf.sprintf "419 Page Expired: %s" message)

let pp_error fmt err =
  let _, message = reason_and_message err in
  Format.pp_print_string fmt message
