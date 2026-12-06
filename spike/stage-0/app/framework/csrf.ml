type token = string

let token_to_string t = t
let token s = Session.csrf_secret s
let form_field_name = "_csrf"
let header_name = "X-CSRF-Token"

let is_safe_method : Shared.Route.Method.t -> bool = function
  | GET -> true
  | POST | PUT | PATCH | DELETE | QUERY -> false

let origin_of_referer ref_str =
  let u = Uri.of_string ref_str in
  match Uri.scheme u, Uri.host u with
  | Some sch, Some host -> (
      match Uri.port u with
      | Some port -> Some (Printf.sprintf "%s://%s:%d" sch host port)
      | None -> Some (Printf.sprintf "%s://%s" sch host))
  | _ -> None

let check_origin ~allowed_origins req =
  if allowed_origins = [] then
    Ok ()
  else
    let candidate =
      match Http.Request.header req "Origin" with
      | Some o when not (String.equal o "null") -> Some o
      | Some _ -> Some "null"
      | None -> (
          match Http.Request.header req "Referer" with
          | Some r -> origin_of_referer r
          | None -> None)
    in
    match candidate with
    | None -> Ok ()
    | Some c ->
        if List.exists (String.equal c) allowed_origins then
          Ok ()
        else
          Error `Origin_mismatch

let constant_time_equal a b =
  Int.equal (String.length a) (String.length b) && Eqaf.equal a b

let verify ~allowed_origins ~session ~form_token req =
  if is_safe_method (Http.Request.meth req) then
    Ok ()
  else
    match check_origin ~allowed_origins req with
    | Error _ as e -> e
    | Ok () ->
        let expected = Session.csrf_secret session in
        let provided =
          match Http.Request.header req header_name with
          | Some t -> Some t
          | None -> (
              match Http.Request.header req "X-XSRF-TOKEN" with
              | Some t -> Some (Uri.pct_decode t)
              | None -> form_token)
        in
        match provided with
        | None | Some "" -> Error `Missing_token
        | Some candidate ->
            if constant_time_equal expected candidate then
              Ok ()
            else
              Error `Invalid_token

let xsrf_cookie_header ~secure session =
  let tok = Uri.pct_encode (Session.csrf_secret session) in
  let sec = if secure then "; Secure" else "" in
  Printf.sprintf "XSRF-TOKEN=%s; Path=/; SameSite=Lax%s" tok sec
