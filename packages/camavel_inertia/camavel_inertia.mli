(** Client-agnostic Inertia v3 server protocol engine supporting partial
    reloads, deferred/merged/scroll props, Precognition validation, history
    encryption, opt-in Node.js SSR, 409 version checks, 303 redirects, and
    shared props. *)

(** {1 Modules and types} *)

module Vite = Vite
module Root_view = Root_view
module Prop = Prop
module Precognition = Precognition
module Ssr = Ssr

module Page : sig
  type 'props spec = {
    component : string;
    props : 'props Camavel_shared.Contract.t;
  }

  val make :
    component:string -> props:'props Camavel_shared.Contract.t -> 'props spec
end

module Config : sig
  type shared_resolver =
    Camavel_http.Request.t ->
    Camavel_http.Session.t ->
    (string * Yojson.Safe.t) list

  type head_resolver = Camavel_http.Request.t -> Camavel_html.node list

  type lang_resolver =
    Camavel_http.Request.t -> Camavel_http.Session.t -> string

  type t = {
    app_id : string;
    asset_version : unit -> string;
    entry_js : string;
    entry_css : string list;
    dev_vite_origin : string option;
    react_refresh : bool;
    encrypt_history : bool;
    ssr : Ssr.config option;
    shared_props : shared_resolver;
    default_head : head_resolver;
    default_lang : lang_resolver;
    render_root : Root_view.props -> string;
  }

  val make :
    ?app_id:string ->
    ?react_refresh:bool ->
    ?encrypt_history:bool ->
    ?ssr:Ssr.config option ->
    ?shared_props:shared_resolver ->
    ?default_head:head_resolver ->
    ?default_lang:lang_resolver ->
    ?render_root:(Root_view.props -> string) ->
    asset_version:(unit -> string) ->
    Vite.resolved_assets ->
    t
end

val escape_json_for_script : Yojson.Safe.t -> string
(** Serializes [Yojson.Safe.t] and delegates directly to
    [Camavel_html.escape_json_for_script]. *)

val is_inertia_request : Camavel_http.Request.t -> bool
(** True when header [X-Inertia] trims case-insensitively to ["true"]. *)

val error_bag_of_request : Camavel_http.Request.t -> string
(** Returns trimmed [X-Inertia-Error-Bag] header when non-empty, or ["default"].
*)

val check_version :
  Config.t -> Camavel_http.Request.t -> Camavel_http.Response.t option
(** On [GET] requests where [is_inertia_request req] is [true] and
    [X-Inertia-Version] is present and unequal to [config.asset_version ()],
    returns [Some resp] with HTTP [409 Conflict], empty body,
    [X-Inertia-Location: <raw_target>], and [Vary: X-Inertia]. *)

val location : req:Camavel_http.Request.t -> string -> Camavel_http.Response.t
(** External redirect: returns [409 Conflict] with [X-Inertia-Location] on
    Inertia XHR requests, and [302 Found] with [Location] on standard browser
    requests. *)

val mark_clear_history : Camavel_http.Session.t -> unit
(** Records a reserved single-hop session flag (["_camavel_clear_history"]) that
    [render] pops once to emit ["clearHistory": true] on the next Inertia or
    initial HTML response (for example, the [GET /login] page immediately
    following [POST /logout]). Does not leak into [page.flash] or [page.props].
*)

val clear_history_on_logout :
  session_of_req:(Camavel_http.Request.t -> Camavel_http.Session.t option) ->
  Camavel_http.Middleware.t
(** Middleware wrapping auth routes: after [next req] returns, checks
    [Session.is_invalidated session]; when [true], invokes [mark_clear_history]
    so the browser wipes encrypted history keys on the redirected destination
    page. *)

val render :
  config:Config.t ->
  session:Camavel_http.Session.t ->
  req:Camavel_http.Request.t ->
  title:string ->
  ?lang:string ->
  ?body_class:string ->
  ?head:Camavel_html.node list ->
  ?shared:(string * Yojson.Safe.t) list ->
  ?lazy_props:(string * (unit -> Yojson.Safe.t)) list ->
  ?props:(string * Prop.t) list ->
  ?encrypt_history:bool ->
  ?clear_history:bool ->
  'props Page.spec ->
  'props ->
  Camavel_http.Response.t
(** Renders an Inertia v3 response. On [X-Inertia: true] XHR visits, returns the
    JSON page object without invoking [config.default_head] or
    [config.default_lang] and without mutating the JSON payload with [lang],
    [body_class], or [head]. On initial HTML requests, resolves [lang] (falling
    back to [config.default_lang req session], default ["en"]), [body_class]
    (default ["cm-body"]), and [head] (appending per-request [head] nodes after
    [config.default_head req], default [[]]), then renders the HTML5 root shell
    via [config.render_root]. *)

val redirect :
  req:Camavel_http.Request.t -> location:string -> Camavel_http.Response.t
(** Coerces redirect status to [303 See Other] when [req] method is [PUT],
    [PATCH], [DELETE], or [QUERY]; emits [302 Found] on [GET] and [POST]. *)

val redirect_to :
  req:Camavel_http.Request.t ->
  ('params, _) Camavel_shared.Route.t ->
  'params ->
  Camavel_http.Response.t

val redirect_with_errors :
  session:Camavel_http.Session.t ->
  req:Camavel_http.Request.t ->
  fallback:string ->
  (string * string list) list ->
  Camavel_http.Response.t
(** Scopes field errors under [error_bag_of_request req] in [session], resolves
    a same-origin path from [Referer] (rejecting external origins,
    scheme-relative URLs, or missing paths in favor of [fallback]), and returns
    [303 See Other] on [PUT]/[PATCH]/[DELETE]/[QUERY] or [302 Found] on
    [POST]/[GET]. *)
