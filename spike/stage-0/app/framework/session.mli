module Principal : sig
  type t = {
    user_id : Shared.Ids.User_id.t;
    email : string;
    email_verified_at : string option;
  }
end

module Verified_principal : sig
  type t

  val of_principal : Principal.t -> t option
  val to_principal : t -> Principal.t
  val verified_at : t -> string
end

module Flash : sig
  type level = [ `Success | `Error | `Info | `Warning ]
  type t = (string * Yojson.Safe.t) list
end

type t

val cookie_name : string
val cookie_header : secure:bool -> string -> string
val sha256_token : string -> string
val csrf_secret : t -> string
val principal : t -> Principal.t option
val set_principal : t -> Principal.t option -> unit
val rotate_id : t -> unit

val put_flash : t -> key:string -> Yojson.Safe.t -> unit
val pop_flash : t -> Flash.t

val put_errors : t -> bag:string -> Domain.Validation.Field_errors.t -> unit
val pop_errors : t -> (string * Domain.Validation.Field_errors.t) list

module Store : sig
  type store

  val db : Db.Pool.t -> store
  val in_memory : unit -> store
  val load_or_create : store -> cookie_token:string option -> t * string
  val persist : store -> t -> raw_token:string -> unit
end
