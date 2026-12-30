type t = {
  env : Camavel.Env.t;
  inertia : Camavel_inertia.Config.t;
  auth : Camavel.Auth.t;
  notify_password_reset :
    tx:Camavel_db.Tx.t ->
    user_id:Starter_shared.Ids.User_id.t ->
    email:string ->
    reset_url:string ->
    unit;
}

val session_key : Camavel_http.Session.t Camavel_http.Request.Attr.key
val form_fields_key : (string * string list) list Camavel_http.Request.Attr.key
val session_exn : Camavel_http.Request.t -> Camavel_http.Session.t
val form_fields : Camavel_http.Request.t -> (string * string list) list
