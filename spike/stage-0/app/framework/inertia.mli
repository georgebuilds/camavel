module Root_props : sig
  type t = {
    app_id : string;
    escaped_page_json : string;
    title : string;
    entry_js : string;
    entry_css : string list;
    dev_vite_origin : string option;
  }
end

module Page : sig
  type 'props spec = {
    component : string;
    props : 'props Shared.Contract.t;
  }
end

module Config : sig
  type t = {
    app_id : string;
    asset_version : unit -> string;
    entry_js : string;
    entry_css : string list;
    dev_vite_origin : string option;
    render_root : Root_props.t -> string;
  }
end

val escape_json_for_script : Yojson.Safe.t -> string
val is_inertia_request : Http.Request.t -> bool
val check_version : Config.t -> Http.Request.t -> Http.Response.t option

val render :
  config:Config.t ->
  session:Session.t ->
  req:Http.Request.t ->
  title:string ->
  ?shared:(string * Yojson.Safe.t) list ->
  'props Page.spec ->
  'props ->
  Http.Response.t

val redirect : req:Http.Request.t -> location:string -> Http.Response.t

val redirect_with_errors :
  session:Session.t ->
  req:Http.Request.t ->
  fallback:string ->
  Domain.Validation.Field_errors.t ->
  Http.Response.t
