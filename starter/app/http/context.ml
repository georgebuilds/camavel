(* MIT License. Request-scoped attributes and application context for starter controllers. *)

type t = {
  env : Camavel.Env.t;
  inertia : Camavel_inertia.Config.t;
  default_team_slug : Starter_shared.Ids.Team_slug.t;
  posts_per_page : int;
  auth : Camavel.Auth.t;
  billing : Camavel_facture.Stripe.service option;
  notify_password_reset :
    tx:Camavel_db.Tx.t ->
    user_id:Starter_shared.Ids.User_id.t ->
    email:string ->
    reset_url:string ->
    unit;
}

let session_key : Camavel_http.Session.t Camavel_http.Request.Attr.key =
  Camavel_http.Session_store.Middleware.session_key

let form_fields_key : (string * string list) list Camavel_http.Request.Attr.key
    =
  Camavel_http.Request.Attr.create_key ~name:"starter.form_fields" ()

let session_exn req = Camavel_http.Session_store.Middleware.require_session req

let form_fields req =
  match Camavel_http.Request.attr form_fields_key req with
  | Some fields -> fields
  | None -> Uri.query_of_encoded (Camavel_http.Request.body req)
