type user = {
  id : Shared.Ids.User_id.t;
  email : string;
  password_hash : string;
  email_verified_at : string option;
}

val to_principal : user -> Framework.Session.Principal.t
val find_by_email : Framework.Db.Pool.t -> string -> user option
val find_by_id : Framework.Db.Pool.t -> Shared.Ids.User_id.t -> user option

val create_user :
  Framework.Db.Tx.t ->
  id:Shared.Ids.User_id.t ->
  email:string ->
  password_hash:string ->
  email_verified_at:string option ->
  unit
