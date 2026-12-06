module Posts_controller = Http.Controllers.Posts
module Http = Framework.Http
module Inertia = Framework.Inertia
module Session = Framework.Session
module Csrf = Framework.Csrf
module Db = Framework.Db

let escape_html s =
  let buf = Buffer.create (String.length s + 16) in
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

let default_render_root (props : Inertia.Root_props.t) : string =
  let head_assets =
    match props.dev_vite_origin with
    | Some origin ->
        Printf.sprintf
          "<script type=\"module\" src=\"%s/@vite/client\"></script>\n  <script type=\"module\" src=\"%s/%s\"></script>"
          (escape_html origin) (escape_html origin) (escape_html props.entry_js)
    | None ->
        let css_links =
          List.map
            (fun href ->
              Printf.sprintf "<link rel=\"stylesheet\" href=\"%s\">" (escape_html href))
            props.entry_css
        in
        let js_tag =
          Printf.sprintf "<script type=\"module\" src=\"%s\"></script>"
            (escape_html props.entry_js)
        in
        String.concat "\n  " (css_links @ [ js_tag ])
  in
  Printf.sprintf
    "<!doctype html>\n\
     <html lang=\"en\">\n\
     <head>\n\
     \  <meta charset=\"utf-8\">\n\
     \  <meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n\
     \  <title>%s</title>\n\
     \  %s\n\
     </head>\n\
     <body>\n\
     \  <div id=\"%s\"></div>\n\
     \  <script id=\"page\" data-page=\"%s\" type=\"application/json\">%s</script>\n\
     </body>\n\
     </html>\n"
    (escape_html props.title) head_assets (escape_html props.app_id)
    (escape_html props.app_id) props.escaped_page_json

let read_file_opt path =
  if not (Sys.file_exists path) then
    None
  else
    try
      let ic = open_in_bin path in
      Fun.protect
        ~finally:(fun () -> close_in ic)
        (fun () ->
          let len = in_channel_length ic in
          Some (really_input_string ic len))
    with _ -> None

let load_vite_manifest ~public_dir =
  let candidates =
    [
      Filename.concat public_dir "build/.vite/manifest.json";
      Filename.concat public_dir "build/manifest.json";
    ]
  in
  match List.find_map read_file_opt candidates with
  | None -> None
  | Some raw -> (
      try
        let hash = "sha256:" ^ Digestif.SHA256.(digest_string raw |> to_hex) in
        let json = Yojson.Safe.from_string raw in
        match Yojson.Safe.Util.member "resources/js/app.ts" json with
        | `Assoc _ as entry ->
            let file =
              "/build/" ^ Yojson.Safe.Util.(member "file" entry |> to_string)
            in
            let css =
              match Yojson.Safe.Util.member "css" entry with
              | `List items ->
                  List.filter_map
                    (function `String s -> Some ("/build/" ^ s) | _ -> None)
                    items
              | _ -> []
            in
            Some (file, css, hash)
        | _ -> None
      with _ -> None)

let make_inertia_config ?(render_root = default_render_root) ~(config : Config.t)
    ~asset_version () : Inertia.Config.t =
  let entry_js, entry_css =
    match config.dev_vite_origin with
    | Some _ -> ("resources/js/app.ts", [])
    | None -> (
        match load_vite_manifest ~public_dir:config.public_dir with
        | Some (js, css, manifest_hash) ->
            if String.equal (Atomic.get asset_version) "v1" then
              Atomic.set asset_version manifest_hash;
            (js, css)
        | None -> ("/build/assets/app.js", []))
  in
  {
    Inertia.Config.app_id = "app";
    asset_version = (fun () -> Atomic.get asset_version);
    entry_js;
    entry_css;
    dev_vite_origin = config.dev_vite_origin;
    render_root;
  }

let with_env ~sw ~stdenv ?(config = Config.from_env ()) ?render_root f =
  let clock = (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let net = (stdenv#net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t) in
  let pool_cfg = Db.default_config (Config.Database_url.to_uri config.database_url) in
  Db.Pool.with_pool ~sw ~clock ~stdenv ~config:pool_cfg (fun db ->
    let asset_version = Atomic.make config.asset_version in
    let inertia = make_inertia_config ?render_root ~config ~asset_version () in
    let env = Env.make ~clock ~net ~db ~config ~inertia ~asset_version () in
    f env)

let content_type_for_path path =
  if Filename.check_suffix path ".js" || Filename.check_suffix path ".mjs" then
    "application/javascript; charset=utf-8"
  else if Filename.check_suffix path ".css" then
    "text/css; charset=utf-8"
  else if Filename.check_suffix path ".json" then
    "application/json; charset=utf-8"
  else if Filename.check_suffix path ".svg" then
    "image/svg+xml"
  else if Filename.check_suffix path ".png" then
    "image/png"
  else
    "application/octet-stream"

let has_parent_segment rel =
  String.split_on_char '/' rel |> List.exists (fun s -> String.equal s "..")

let try_serve_static ~(public_dir : string) (req : Http.Request.t) =
  let p = Http.Request.path req in
  if Http.Request.meth req = Shared.Route.Method.GET && String.starts_with ~prefix:"/build/" p then
    let rel = String.sub p 1 (String.length p - 1) in
    if has_parent_segment rel then
      Some (Http.Response.empty Http.Status.bad_request)
    else
      let full = Filename.concat public_dir rel in
      match read_file_opt full with
      | Some content ->
          let headers =
            Http.Headers.of_list
              [
                ("Content-Type", content_type_for_path full);
                ("Cache-Control", "public, max-age=31536000, immutable");
              ]
          in
          Some (Http.Response.make ~headers Http.Status.ok (Http.Body.String content))
      | None -> Some (Http.Response.empty Http.Status.not_found)
  else
    None

let is_csrf_exempt path =
  String.equal path "/bench/upload" || String.equal path "/healthz"

let make_handler (env : Env.t) : Http.handler =
  let all_bindings = Routes.Web.bindings @ Routes.Api.bindings in
  fun req ->
    match try_serve_static ~public_dir:env.config.public_dir req with
    | Some resp -> resp
    | None ->
        let path = Http.Request.path req in
        if String.equal path "/healthz" || String.equal path "/bench/upload" then
          let dummy_session, _ = Session.Store.load_or_create (Session.Store.in_memory ()) ~cookie_token:None in
          let ctx : Posts_controller.context = { env; session = dummy_session } in
          Http.Router.dispatch ~env:ctx
            ~load_principal:(fun _ -> None)
            ~on_unauthenticated:(fun _ _ -> Http.Response.empty Http.Status.unauthorized)
            ~on_unverified:(fun _ _ -> Http.Response.empty Http.Status.forbidden)
            all_bindings req
        else
          let cookie_token = Http.Request.cookie req Session.cookie_name in
          let session, raw_token =
            Session.Store.load_or_create env.sessions ~cookie_token
          in
          let with_cookies resp =
            Session.Store.persist env.sessions session ~raw_token;
            resp
            |> Http.Response.add_header "Set-Cookie"
                 (Session.cookie_header ~secure:env.config.secure_cookies raw_token)
            |> Http.Response.add_header "Set-Cookie"
                 (Csrf.xsrf_cookie_header ~secure:env.config.secure_cookies session)
          in
          match Inertia.check_version env.inertia req with
          | Some conflict_resp -> with_cookies conflict_resp
          | None ->
              let csrf_ok =
                if is_csrf_exempt path || String.starts_with ~prefix:"/api/" path then
                  Ok ()
                else
                  Csrf.verify ~allowed_origins:env.config.allowed_origins ~session
                    ~form_token:None req
              in
              match csrf_ok with
              | Error reason ->
                  let code =
                    match reason with
                    | `Missing_token -> "missing_csrf_token"
                    | `Invalid_token -> "invalid_csrf_token"
                    | `Origin_mismatch -> "origin_mismatch"
                  in
                  Http.Response.json Http.Status.csrf_mismatch
                    (`Assoc [ ("error", `String code) ])
                  |> with_cookies
              | Ok () ->
                  let ctx : Posts_controller.context = { env; session } in
                  let on_unauthenticated group _req =
                    match group with
                    | Shared.Route.Group.Api ->
                        Http.Response.json Http.Status.unauthorized
                          (`Assoc [ ("error", `String "unauthenticated") ])
                    | Shared.Route.Group.Web ->
                        Http.Response.redirect ~status:Http.Status.found
                          (Shared.Route.url Shared.Web_paths.login_show ())
                  in
                  let on_unverified group _req =
                    match group with
                    | Shared.Route.Group.Api ->
                        Http.Response.json Http.Status.forbidden
                          (`Assoc [ ("error", `String "email_unverified") ])
                    | Shared.Route.Group.Web ->
                        Http.Response.text Http.Status.forbidden "Email address not verified"
                  in
                  let resp =
                    Http.Router.dispatch ~env:ctx
                      ~load_principal:(fun _ -> Session.principal session)
                      ~on_unauthenticated ~on_unverified all_bindings req
                  in
                  with_cookies resp

let serve ?engine ?(server_config = Http.Server_config.default) ?bind ?on_ready
    ~sw ~stdenv ~(env : Env.t) ~stop () =
  let bind =
    match bind with
    | Some b -> b
    | None ->
        Http.bind_from_env ~default_host:env.config.host ~default_port:env.config.port ()
  in
  let eio_env =
    object
      method net = (stdenv#net :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t)
      method clock = (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t)
    end
  in
  let handler = make_handler env in
  Http.serve ?engine ~sw ~env:eio_env ~config:server_config ~bind ~stop ?on_ready handler
