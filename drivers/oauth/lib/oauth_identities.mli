(** Opt-in [oauth_identities] dual-dialect SQL migration helper and
    takeover-safe social account linking state machine. *)

(** {1 Types and operations} *)

type record = {
  id : string;
  user_id : Camavel_shared.Ids.User_id.t;
  provider : string;
  provider_user_id : string;
  email : string option;
  linked_at : string;
}

type linking_policy =
  | Require_explicit_link
  | Auto_link_verified_only
      (** Links an unauthenticated OAuth login to an existing local [users] row
          ONLY when BOTH [profile.email_verified = true] AND local
          [users.email_verified_at <> None]. Does not automatically link
          unverified emails. *)

type link_outcome =
  | Logged_in_existing_identity of Camavel_http.Session.Principal.t
  | Linked_to_current_user of Camavel_http.Session.Principal.t
  | Auto_linked_verified_user of Camavel_http.Session.Principal.t
  | Provisioned_new_user of Camavel_http.Session.Principal.t

type link_error =
  | Session_required
      (** Returned when [mode = Oauth_client.Link_existing_account] is invoked
          without an authenticated principal in [session]. *)
  | Unverified_email_link_blocked of { provider : string; email : string }
  | Account_exists_requires_login_to_link of { email : string }
  | Already_linked_to_another_user of { provider : string }
  | Missing_verified_email_for_registration of { provider : string }
  | Invalid_email of string

val pp_link_error : Format.formatter -> link_error -> unit

val locked_oauth_password_sentinel : string
(** Equal to ["!oauth_locked"]; rejected by [Camavel.Auth.Password.verify] so
    OAuth-provisioned accounts cannot authenticate with passwords until reset.
*)

module Migration : sig
  val postgres_sql : string
  val sqlite_sql : string
  val source : directory:string -> Camavel_migrations.Migration_source.t
end

val ensure_registered : unit -> unit

val find_by_provider_subject :
  Camavel_db.Pool.t ->
  provider:string ->
  provider_user_id:string ->
  record option

val list_for_user :
  Camavel_db.Pool.t -> user_id:Camavel_shared.Ids.User_id.t -> record list

val unlink :
  Camavel_db.Tx.t ->
  user_id:Camavel_shared.Ids.User_id.t ->
  provider:string ->
  int

val resolve_and_sign_in :
  pool:Camavel_db.Pool.t ->
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  session:Camavel_http.Session.t ->
  ?policy:linking_policy ->
  ?allow_registration:bool ->
  new_user_id:(unit -> Camavel_shared.Ids.User_id.t) ->
  new_identity_id:(unit -> string) ->
  mode:Oauth_client.mode ->
  Oauth_client.profile ->
  (link_outcome, link_error) result
(** Executes the takeover-safe linking state machine inside [Camavel_db.Tx],
    calls [Session.regenerate ~rotate_csrf:true session], and binds
    [Principal.t] on every successful outcome. *)
