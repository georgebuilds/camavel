(* MIT License. JSON API route bindings for starter Posts. *)

module R = Camavel_http.Router
module S = Camavel_sanctum
module A = Starter_shared.Api_paths
module C = Http.Controllers.Posts
module Att = Http.Controllers.Post_attachments

let max_api_body_bytes = 65_536

let max_attachment_body_bytes =
  Http.Requests.Upload_attachment.upload_limits.max_total_bytes

let health_config (ctx : Http.Context.t) =
  Camavel.Health.default_config ~service_name:ctx.env.config.app_name
    ~readyz_timeout_s:ctx.env.config.readyz_timeout_s
    ?metrics_bearer_token:ctx.env.config.metrics_bearer_token ()

(* One declaration per route keeps the mounted metadata order identical to
   [Starter_shared.Api_paths.all_meta]. [Token] routes are split out below: they
   run inside [Camavel_sanctum.token_scope], the rest keep cookie CSRF. *)
type binding =
  | Cookie of Http.Context.t R.entry
  | Token of S.Ability.requirement * Http.Context.t R.entry

let routes =
  [
    Token
      ( S.Ability.All [ "posts:read" ],
        R.authenticated A.api_posts_index C.index_api );
    Token
      ( S.Ability.All [ "posts:read" ],
        R.authenticated A.api_posts_show C.show_api );
    Token
      ( S.Ability.All [ "posts:write" ],
        R.authenticated ~max_body_bytes:max_api_body_bytes A.api_posts_update
          C.update_api );
    Token
      ( S.Ability.All [ "posts:publish" ],
        R.verified ~max_body_bytes:max_api_body_bytes A.api_posts_publish
          C.publish_api );
    Cookie (R.authenticated A.api_post_attachments_index Att.index_api);
    Cookie
      (R.authenticated ~max_body_bytes:max_attachment_body_bytes
         A.api_post_attachments_store Att.store_api);
    Cookie (R.authenticated A.api_post_attachments_download Att.download);
    Cookie (R.authenticated A.api_post_attachments_delete Att.delete_api);
    Cookie
      (R.public A.healthz (fun (ctx : Http.Context.t) () req ->
           Camavel.Health.healthz_response ~telemetry:ctx.env.telemetry
             ~config:(health_config ctx) req));
    Cookie
      (R.public A.readyz (fun (ctx : Http.Context.t) () req ->
           Camavel.Health.readyz_response ~pool:ctx.env.db
             ?shutdown:ctx.env.shutdown ~telemetry:ctx.env.telemetry
             ~config:(health_config ctx) req));
  ]

let entry = function Cookie entry -> entry | Token (_, entry) -> entry
let bindings = List.map entry routes

let cookie_bindings =
  List.filter_map
    (function Cookie entry -> Some entry | Token _ -> None)
    routes

let token_entries =
  List.filter_map
    (function
      | Token (requirement, entry) ->
          Some (S.Middleware.requires requirement entry)
      | Cookie _ -> None)
    routes

let default_rate_limits ~proxies =
  [
    Camavel_http.Rate_limit.Rule.per_minute ~name:"starter.api" ~limit:120
      ~key_by:(S.Rate.key_by ~proxies ());
  ]

let load_principal req =
  match S.Credential.principal req with
  | Some principal -> Some principal
  | None -> (
      match Camavel_http.Request.attr Http.Context.session_key req with
      | Some session -> Camavel_http.Session.principal session
      | None -> None)

let has_credential req = Option.is_some (S.Credential.get req)

let skip_persist_key : bool ref Camavel_http.Request.Attr.key =
  Camavel_http.Request.Attr.create_key ~name:"starter.api.skip_session_persist"
    ()

(* The session wrapper checks the original request after dispatch. Share the
   flag with the matched scope through request copies, including method overrides. *)
let track_session_persistence next req =
  next (Camavel_http.Request.with_attr skip_persist_key (ref false) req)

let skip_session_persist req =
  match Camavel_http.Request.attr skip_persist_key req with
  | Some skip -> !skip
  | None -> false

let authenticate ~(env : Camavel.Env.t) =
  let principal_of_user_id (user_id : Camavel_shared.Ids.User_id.t) =
    match Models.Accounts.find_by_id env.db user_id with
    | None -> None
    | Some user ->
        Some
          {
            Camavel_http.Session.Principal.user_id = user.id;
            email = user.email;
            email_verified_at = user.email_verified_at;
          }
  in
  let authenticate =
    S.Middleware.authenticate_with_failure_limit ~pool:env.db
      ~app_key:env.config.app_key ~clock:env.clock
      ~find_token:(S.Store.find_by_lookup_id env.db)
      ~principal_of_user_id ()
  in
  fun next req ->
    (match Camavel_http.Request.attr skip_persist_key req with
    | Some skip -> skip := S.Middleware.bearer_request req
    | None -> ());
    authenticate next req

let entries ~env ~rate ~csrf =
  [
    R.scope ~middleware:[ rate; csrf ] cookie_bindings;
    S.Middleware.token_scope ~authenticate:(authenticate ~env)
      ~middleware:[ rate; csrf ] token_entries;
  ]
