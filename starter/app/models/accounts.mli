type user = {
  id : Starter_shared.Ids.User_id.t;
  email : string;
  password_hash : string;
  email_verified_at : string option;
  created_at : string;
}

val find_by_id :
  Camavel_db.Pool.t -> Starter_shared.Ids.User_id.t -> user option

val find_by_id_or_fail :
  Camavel_db.Pool.t ->
  Starter_shared.Ids.User_id.t ->
  (user, [> `Not_found of Camavel_db.Error.not_found ]) result

val find_by_email : Camavel_db.Pool.t -> string -> user option
val find_by_email_tx : Camavel_db.Tx.t -> string -> user option

val load_by_ids : Camavel_db.Pool.t -> string list -> (string * user) list
(** Executes a single parameterized [WHERE id IN (...)] query via
    [Camavel_db.Query.Batch_loader.in_clause_request]. *)

val create_user :
  Camavel_db.Tx.t ->
  id:Starter_shared.Ids.User_id.t ->
  email:string ->
  password_hash:string ->
  email_verified_at:string option ->
  (user, [ `Email_taken ]) result

val register_user_tx :
  Camavel_db.Tx.t ->
  id:Starter_shared.Ids.User_id.t ->
  email:Domain.Email.t ->
  password_hash:string ->
  ?email_verified_at:string ->
  unit ->
  (user, Camavel.Validation.Field_errors.t) result

val update_password_hash :
  Camavel_db.Tx.t ->
  id:Starter_shared.Ids.User_id.t ->
  password_hash:string ->
  unit

val rehash :
  Camavel_db.Tx.t ->
  user_id:Starter_shared.Ids.User_id.t ->
  expected:string ->
  password_hash:Camavel.Auth.Password.encoded_hash ->
  unit

val auth_repository : Camavel.Auth.repository
val ensure_registered : unit -> unit
