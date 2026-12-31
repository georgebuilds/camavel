(* MIT License. Access-indexed GADT HTTP router with Web and Api access guards. *)

type 'env entry =
  | Route_entry : {
      route : ('params, 'access) Camavel_shared.Route.t;
      max_body_bytes : int option;
      csrf_policy : Csrf.policy;
      middleware : Middleware.t list;
      invoke :
        'env ->
        load_principal:(Request.t -> Session.Principal.t option) ->
        on_unauthenticated:
          (Camavel_shared.Route.Group.t -> Request.t -> Response.t) ->
        on_unverified:(Camavel_shared.Route.Group.t -> Request.t -> Response.t) ->
        'params ->
        Request.t ->
        Response.t;
    }
      -> 'env entry
  | Scope_entry : {
      prefix : string option;
      middleware : Middleware.t list;
      entries : 'env entry list;
    }
      -> 'env entry
  | Mount_entry : {
      prefix : string;
      middleware : Middleware.t list;
      handler : Middleware.handler;
    }
      -> 'env entry

type 'env compiled_entry =
  | Compiled_route : {
      route : ('params, 'access) Camavel_shared.Route.t;
      max_body_bytes : int option;
      csrf_policy : Csrf.policy;
      middleware : Middleware.t list;
      invoke :
        'env ->
        load_principal:(Request.t -> Session.Principal.t option) ->
        on_unauthenticated:
          (Camavel_shared.Route.Group.t -> Request.t -> Response.t) ->
        on_unverified:(Camavel_shared.Route.Group.t -> Request.t -> Response.t) ->
        'params ->
        Request.t ->
        Response.t;
    }
      -> 'env compiled_entry
  | Compiled_mount : {
      prefix : string;
      middleware : Middleware.t list;
      handler : Middleware.handler;
    }
      -> 'env compiled_entry

let normalize_prefix raw =
  let segs =
    String.split_on_char '/' (String.trim raw)
    |> List.filter (fun s -> String.length s > 0)
  in
  match segs with [] -> "/" | xs -> "/" ^ String.concat "/" xs

let join_prefix outer inner =
  let o = normalize_prefix outer in
  let i = normalize_prefix inner in
  if String.equal o "/" then i else if String.equal i "/" then o else o ^ i

let public ?max_body_bytes ?(csrf_policy = Csrf.Enforce) ?(middleware = [])
    route fn =
  Route_entry
    {
      route;
      max_body_bytes;
      csrf_policy;
      middleware;
      invoke =
        (fun env
          ~load_principal:_
          ~on_unauthenticated:_
          ~on_unverified:_
          params
          req
        -> fn env params req);
    }

let authenticated ?max_body_bytes ?(csrf_policy = Csrf.Enforce)
    ?(middleware = []) route fn =
  Route_entry
    {
      route;
      max_body_bytes;
      csrf_policy;
      middleware;
      invoke =
        (fun env
          ~load_principal
          ~on_unauthenticated
          ~on_unverified:_
          params
          req
        ->
          match load_principal req with
          | Some p -> fn env p params req
          | None -> on_unauthenticated (Camavel_shared.Route.group route) req);
    }

let verified ?max_body_bytes ?(csrf_policy = Csrf.Enforce) ?(middleware = [])
    route fn =
  Route_entry
    {
      route;
      max_body_bytes;
      csrf_policy;
      middleware;
      invoke =
        (fun env
          ~load_principal
          ~on_unauthenticated
          ~on_unverified
          params
          req
        ->
          match load_principal req with
          | None -> on_unauthenticated (Camavel_shared.Route.group route) req
          | Some p -> (
              match Session.Verified_principal.of_principal p with
              | Some vp -> fn env vp params req
              | None -> on_unverified (Camavel_shared.Route.group route) req));
    }

let scope ?prefix ?(middleware = []) entries =
  Scope_entry { prefix; middleware; entries }

let mount ~prefix ?(middleware = []) handler =
  Mount_entry { prefix = normalize_prefix prefix; middleware; handler }

let rec compile_entries ~prefix_opt ~outer_mw entries =
  List.concat_map (compile_entry ~prefix_opt ~outer_mw) entries

and compile_entry ~prefix_opt ~outer_mw = function
  | Route_entry { route; max_body_bytes; csrf_policy; middleware; invoke } ->
      let route =
        match prefix_opt with
        | None -> route
        | Some pref -> Camavel_shared.Route.with_prefix pref route
      in
      [
        Compiled_route
          {
            route;
            max_body_bytes;
            csrf_policy;
            middleware = outer_mw @ middleware;
            invoke;
          };
      ]
  | Scope_entry { prefix; middleware; entries } ->
      let next_prefix =
        match (prefix_opt, prefix) with
        | None, None -> None
        | Some p, None -> Some p
        | None, Some p -> Some (normalize_prefix p)
        | Some o, Some i -> Some (join_prefix o i)
      in
      compile_entries ~prefix_opt:next_prefix ~outer_mw:(outer_mw @ middleware)
        entries
  | Mount_entry { prefix; middleware; handler } ->
      let full_prefix =
        match prefix_opt with
        | None -> normalize_prefix prefix
        | Some o -> join_prefix o prefix
      in
      [
        Compiled_mount
          { prefix = full_prefix; middleware = outer_mw @ middleware; handler };
      ]

let meta entries =
  compile_entries ~prefix_opt:None ~outer_mw:[] entries
  |> List.filter_map (function
    | Compiled_route { route; _ } -> Some (Camavel_shared.Route.meta route)
    | Compiled_mount _ -> None)

let csrf_policy_for_request entries req =
  let compiled = compile_entries ~prefix_opt:None ~outer_mw:[] entries in
  let req_path = Request.path req in
  let req_meth = Request.meth req in
  let find meth =
    List.find_map
      (function
        | Compiled_mount _ -> None
        | Compiled_route { route; csrf_policy; _ } ->
            if
              Camavel_shared.Route.meth route = meth
              && Option.is_some (Camavel_shared.Route.match_path route req_path)
            then Some csrf_policy
            else None)
      compiled
  in
  let policy =
    match find req_meth with
    | None when req_meth = Method.HEAD -> find Method.GET
    | found -> found
  in
  Option.value policy ~default:Csrf.Enforce

let match_mount_prefix ~prefix req_path =
  if String.equal prefix "/" then Some req_path
  else if String.equal req_path prefix then Some "/"
  else
    let with_slash = prefix ^ "/" in
    if String.starts_with ~prefix:with_slash req_path then
      let plen = String.length prefix in
      Some (String.sub req_path plen (String.length req_path - plen))
    else None

let append_unique_method acc meth_str =
  if List.exists (String.equal meth_str) acc then acc else acc @ [ meth_str ]

let with_route_body_cap ~max_bytes next req =
  match Request.content_length req with
  | Some cl when cl > Int64.of_int max_bytes ->
      Response.content_too_large_for_request ~max_bytes req
  | _ -> (
      let capped_req = Request.override_max_body_bytes max_bytes req in
      try next capped_req
      with Request.Payload_too_large { max_bytes = limit; _ } ->
        Response.content_too_large_for_request ~max_bytes:limit req)

let dispatch ~env ?default_max_body_bytes ~load_principal ~on_unauthenticated
    ~on_unverified entries =
  let compiled = compile_entries ~prefix_opt:None ~outer_mw:[] entries in
  fun req ->
    let req_path = Request.path req in
    let req_meth = Request.meth req in
    let matched_methods = ref [] in
    let head_fallback = ref None in
    let rec find = function
      | [] -> (
          match (!head_fallback, !matched_methods) with
          | Some respond, _ -> respond ()
          | None, [] -> Response.empty Status.not_found
          | None, methods ->
              let methods =
                if List.mem "GET" methods then
                  append_unique_method methods "HEAD"
                else methods
              in
              Response.empty Status.method_not_allowed
              |> Response.with_header "Allow" (String.concat ", " methods))
      | Compiled_mount { prefix; middleware; handler } :: rest -> (
          match match_mount_prefix ~prefix req_path with
          | None -> find rest
          (* A GET route that precedes the mount also answers HEAD. *)
          | Some _ when Option.is_some !head_fallback -> find rest
          | Some stripped_path ->
              let full_mount_prefix =
                let existing = Request.mount_prefix req in
                if String.equal existing "" then prefix
                else join_prefix existing prefix
              in
              let mounted_req =
                Request.with_mounted_path ~prefix:full_mount_prefix
                  ~path:stripped_path req
              in
              let cap_mw =
                match default_max_body_bytes with
                | Some cap -> [ Middleware.with_body_cap ~max_bytes:cap ]
                | None -> []
              in
              Middleware.pipeline (middleware @ cap_mw) handler mounted_req)
      | Compiled_route { route; max_body_bytes; middleware; invoke; _ } :: rest
        -> (
          match Camavel_shared.Route.match_path route req_path with
          | None -> find rest
          | Some params ->
              let route_meth = Camavel_shared.Route.meth route in
              let respond () =
                let cap_mw =
                  match (max_body_bytes, default_max_body_bytes) with
                  | Some cap, _ -> [ with_route_body_cap ~max_bytes:cap ]
                  | None, Some cap ->
                      [ Middleware.with_body_cap ~max_bytes:cap ]
                  | None, None -> []
                in
                let leaf r =
                  invoke env ~load_principal ~on_unauthenticated ~on_unverified
                    params r
                in
                Middleware.pipeline (middleware @ cap_mw) leaf req
              in
              if route_meth = req_meth then respond ()
              else (
                if
                  req_meth = Method.HEAD && route_meth = Method.GET
                  && Option.is_none !head_fallback
                then head_fallback := Some respond;
                matched_methods :=
                  append_unique_method !matched_methods
                    (Method.to_string route_meth);
                find rest))
    in
    find compiled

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

let is_inertia_req req =
  match Request.header req "X-Inertia" with
  | Some v -> String.equal (String.lowercase_ascii (String.trim v)) "true"
  | None -> false

module Web = struct
  let intended_url_session_key = "auth.intended_url"

  let has_forbidden_target_chars s =
    let len = String.length s in
    let rec loop i =
      if i >= len then false
      else
        let c = s.[i] in
        let code = Char.code c in
        if c = '\\' || code <= 0x1f || code = 0x7f then true else loop (i + 1)
    in
    loop 0

  let path_only raw =
    let len = String.length raw in
    let rec find_stop i =
      if i >= len then len
      else if raw.[i] = '?' || raw.[i] = '#' then i
      else find_stop (i + 1)
    in
    String.sub raw 0 (find_stop 0)

  let is_disallowed_intended_path p =
    let low = String.lowercase_ascii p in
    match low with
    | "/login" | "/logout" | "/register" | "/forgot-password"
    | "/reset-password" | "/html/login" | "/html/logout" | "/html/register"
    | "/html/forgot-password" | "/html/reset-password" | "/_dev" ->
        true
    | _ -> String.starts_with ~prefix:"/_dev/" low

  let sanitize_intended_target raw =
    let len = String.length raw in
    if len = 0 then None
    else if raw.[0] <> '/' then None
    else if len >= 2 && raw.[1] = '/' then None
    else if has_forbidden_target_chars raw then None
    else if is_disallowed_intended_path (path_only raw) then None
    else Some raw

  let pop_intended_url session ~fallback =
    let raw_opt = Session.get session ~key:intended_url_session_key in
    Session.remove session ~key:intended_url_session_key;
    match raw_opt with
    | None -> fallback
    | Some raw -> (
        match sanitize_intended_target raw with
        | Some valid -> valid
        | None -> fallback)

  let default_unverified_response ?(verification_url = "/email/verify") req =
    let accepts_json_only =
      (not (is_inertia_req req))
      &&
      match Request.header req "Accept" with
      | Some v -> contains_ci ~sub:"application/json" v
      | None -> false
    in
    let resp =
      if accepts_json_only then
        Response.json Status.forbidden
          (`Assoc
             [
               ("error", `String "email_unverified");
               ("message", `String "Email address verification is required.");
               ("verificationUrl", `String verification_url);
             ])
      else
        let escaped_url = html_escape verification_url in
        let body =
          Printf.sprintf
            "<!DOCTYPE html><html lang=\"en\"><head><meta \
             charset=\"utf-8\"><title>403 Verification \
             Required</title></head><body><h1>Email Verification \
             Required</h1><p>Please verify your email address before \
             continuing.</p><p><a href=\"%s\">Verify your email \
             address</a></p></body></html>"
            escaped_url
        in
        Response.html Status.forbidden body
    in
    resp
    |> Response.with_header "X-Camavel-Auth-Reason" "email_unverified"
    |> Response.add_vary "X-Inertia"
    |> Response.with_header "Cache-Control" "no-store, private"

  let dispatch ~env ?default_max_body_bytes ?(middleware = [])
      ?session_of_request ?on_unverified ~login_url ~load_principal entries =
    let on_unauthenticated _group req =
      (if
         Request.meth req = Method.GET
         && Option.is_none (Request.header req "X-Inertia-Partial-Data")
       then
         match session_of_request with
         | None -> ()
         | Some get_session -> (
             match get_session req with
             | None -> ()
             | Some session -> (
                 match sanitize_intended_target (Request.raw_target req) with
                 | Some target ->
                     Session.put session ~key:intended_url_session_key target
                 | None -> ())));
      let status =
        if is_inertia_req req then
          match Request.meth req with
          | Method.PUT | Method.PATCH | Method.DELETE | Method.QUERY ->
              Status.see_other
          | Method.GET | Method.POST | Method.HEAD | Method.OPTIONS ->
              Status.found
        else if Method.is_state_changing (Request.meth req) then
          Status.see_other
        else Status.found
      in
      Response.redirect ~status login_url
      |> Response.add_vary "X-Inertia"
      |> Response.with_header "Cache-Control" "no-store, private"
    in
    let on_unverified_handler _group req =
      match on_unverified with
      | Some fn -> fn req
      | None -> default_unverified_response req
    in
    let base =
      dispatch ~env ?default_max_body_bytes ~load_principal ~on_unauthenticated
        ~on_unverified:on_unverified_handler entries
    in
    Middleware.pipeline middleware base
end

module Api = struct
  let dispatch ~env ?default_max_body_bytes ?(middleware = []) ~load_principal
      entries =
    let on_unauthenticated _group _req =
      Response.json Status.unauthorized
        (`Assoc
           [
             ("error", `String "unauthenticated");
             ("message", `String "Authentication required.");
           ])
      |> Response.with_header "Cache-Control" "no-store, private"
    in
    let on_unverified _group _req =
      Response.json Status.forbidden
        (`Assoc
           [
             ("error", `String "email_unverified");
             ("message", `String "Email address verification is required.");
           ])
      |> Response.with_header "Cache-Control" "no-store, private"
    in
    let base =
      dispatch ~env ?default_max_body_bytes ~load_principal ~on_unauthenticated
        ~on_unverified entries
    in
    Middleware.pipeline middleware base
end
