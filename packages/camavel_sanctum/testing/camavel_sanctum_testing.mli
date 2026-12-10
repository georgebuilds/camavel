(** Test helpers for issuing [camavel_sanctum] tokens.

    This is a findlib sublibrary ([camavel_sanctum.testing]) so [camavel_test]
    in the core framework does not depend on the optional token package.
    Application feature suites add it as a test-only dependency. *)

(** {1 Issuance} *)

type issued = {
  token : Camavel_sanctum.Store.token;
  plain : string;
      (** The complete token string, revealed once for the test that uses it. *)
}

val authorization_header : issued -> string * string
(** [("Authorization", "Bearer <plain>")] for a [Test_client] or raw request. *)

val issue :
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  pool:Camavel_db.Pool.t ->
  user_id:Camavel_shared.Ids.User_id.t ->
  ?name:string ->
  ?abilities:string list ->
  ?origin:Camavel_sanctum.Store.origin ->
  ?origin_ref:string ->
  ?created_at:Ptime.t ->
  ?expires_at:Ptime.t ->
  unit ->
  issued
(** Generates a fresh token, inserts it for [user_id], and returns the row and
    the one-time plain string. Defaults: name ["test token"], abilities
    [["posts:read"]], origin [Cli], creation time from [clock], and expiry 90
    days after creation. Insertion runs in one transaction. *)
