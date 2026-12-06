type 'env entry =
  | Route_entry : {
      route : ('params, 'access) Camavel_shared.Route.t;
      max_body_bytes : int option;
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

let public ?max_body_bytes ?(middleware = []) route fn =
  Route_entry
    {
      route;
      max_body_bytes;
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

let authenticated ?max_body_bytes ?(middleware = []) route fn =
  Route_entry
    {
      route;
      max_body_bytes;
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

let verified ?max_body_bytes ?(middleware = []) route fn =
  Route_entry
    {
      route;
      max_body_bytes;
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
  | Route_entry { route; max_body_bytes; middleware; invoke } ->
      let route =
        match prefix_opt with
        | None -> route
        | Some pref -> Camavel_shared.Route.with_prefix pref route
      in
      [
        Compiled_route
          { route; max_body_bytes; middleware = outer_mw @ middleware; invoke };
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

let dispatch ~env ?default_max_body_bytes ~load_principal ~on_unauthenticated
    ~on_unverified entries =
  let compiled = compile_entries ~prefix_opt:None ~outer_mw:[] entries in
  fun req ->
    let req_path = Request.path req in
    let req_meth = Request.meth req in
    let matched_methods = ref [] in
    let rec find = function
      | [] -> (
          match !matched_methods with
          | [] -> Response.empty Status.not_found
          | methods ->
              Response.empty Status.method_not_allowed
              |> Response.with_header "Allow" (String.concat ", " methods))
      | Compiled_mount { prefix; middleware; handler } :: rest -> (
          match match_mount_prefix ~prefix req_path with
          | None -> find rest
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
      | Compiled_route { route; max_body_bytes; middleware; invoke } :: rest
        -> (
          match Camavel_shared.Route.match_path route req_path with
          | None -> find rest
          | Some params ->
              let route_meth = Camavel_shared.Route.meth route in
              if route_meth = req_meth then
                let effective_cap =
                  match max_body_bytes with
                  | Some _ as c -> c
                  | None -> default_max_body_bytes
                in
                let cap_mw =
                  match effective_cap with
                  | Some cap -> [ Middleware.with_body_cap ~max_bytes:cap ]
                  | None -> []
                in
                let leaf r =
                  invoke env ~load_principal ~on_unauthenticated ~on_unverified
                    params r
                in
                Middleware.pipeline (middleware @ cap_mw) leaf req
              else (
                matched_methods :=
                  append_unique_method !matched_methods
                    (Method.to_string route_meth);
                find rest))
    in
    find compiled

module Web = struct
  let dispatch ~env ?default_max_body_bytes ?(middleware = []) ~login_url
      ~load_principal entries =
    let on_unauthenticated _group req =
      let status =
        if Method.is_state_changing (Request.meth req) then Status.see_other
        else Status.found
      in
      Response.redirect ~status login_url
    in
    let on_unverified _group _req =
      Response.text Status.forbidden
        "403 Forbidden: email verification required"
    in
    let base =
      dispatch ~env ?default_max_body_bytes ~load_principal ~on_unauthenticated
        ~on_unverified entries
    in
    Middleware.pipeline middleware base
end

module Api = struct
  let dispatch ~env ?default_max_body_bytes ?(middleware = []) ~load_principal
      entries =
    let on_unauthenticated _group _req =
      Response.json Status.unauthorized
        (`Assoc [ ("error", `String "unauthenticated") ])
    in
    let on_unverified _group _req =
      Response.json Status.forbidden
        (`Assoc [ ("error", `String "email_unverified") ])
    in
    let base =
      dispatch ~env ?default_max_body_bytes ~load_principal ~on_unauthenticated
        ~on_unverified entries
    in
    Middleware.pipeline middleware base
end
