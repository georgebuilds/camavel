(* MIT License. Request-scoped attributes and application context for starter controllers. *)

type t = {
  env : Camavel.Env.t;
  inertia : Camavel_inertia.Config.t;
  default_team_slug : Starter_shared.Ids.Team_slug.t;
}

val session_key : Camavel_http.Session.t Camavel_http.Request.Attr.key
val form_fields_key : (string * string list) list Camavel_http.Request.Attr.key
val session_exn : Camavel_http.Request.t -> Camavel_http.Session.t
val form_fields : Camavel_http.Request.t -> (string * string list) list
