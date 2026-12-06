(** Typed session state, authenticated and verified principal markers, flash
    messages, and session fixation rotation. *)

(** {1 Modules and types} *)

module Principal : sig
  type t = {
    user_id : Camavel_shared.Ids.User_id.t;
    email : string;
    email_verified_at : string option;
  }

  val equal : t -> t -> bool
  val pp : Format.formatter -> t -> unit
end

module Verified_principal : sig
  type t

  val of_principal : Principal.t -> t option
  val to_principal : t -> Principal.t
  val user_id : t -> Camavel_shared.Ids.User_id.t
  val email : t -> string
  val verified_at : t -> string
  val equal : t -> t -> bool
  val pp : Format.formatter -> t -> unit
end

module Flash : sig
  type level = [ `Success | `Error | `Info | `Warning ]
  type t = (string * Yojson.Safe.t) list

  val key_of_level : level -> string
end

type t

val max_cookie_bytes : int
(** Equal to [4096] per RFC 6265. *)

val sha256_token : string -> string
val id : t -> string
val csrf_secret : t -> string
val principal : t -> Principal.t option
val set_principal : t -> Principal.t option -> unit
val regenerate : ?rotate_csrf:bool -> t -> unit
val rotate_id : t -> unit

val invalidate : t -> unit
(** Clears [principal], key/value [data], [flash], and [errors], records the
    previous SHA-256 token digest as retired, and generates a fresh anonymous
    session token and CSRF secret. *)

val is_invalidated : t -> bool
val loaded_from_store : t -> bool
val needs_persist : t -> bool
val touch : t -> unit

val drain_retired_token_hashes : t -> string list
(** Returns and clears the list of 64-char SHA-256 digests superseded during
    this request by [regenerate], [rotate_id], or [invalidate]. *)

val created_at_s : t -> float
val remember_me : t -> bool
val set_remember_me : t -> bool -> unit
val get : t -> key:string -> string option
val put : t -> key:string -> string -> unit
val remove : t -> key:string -> unit
val clear : t -> unit
val put_flash : t -> key:string -> Yojson.Safe.t -> unit
val put_flash_message : t -> level:Flash.level -> string -> unit
val peek_flash : t -> Flash.t
val pop_flash : t -> Flash.t
val put_errors : t -> ?bag:string -> Field_errors.t -> unit
val peek_errors : t -> (string * Field_errors.t) list
val pop_errors : t -> (string * Field_errors.t) list

val cookie_header :
  cookie_name:string -> max_age_s:int -> secure:bool -> string -> string

val clear_cookie_header : cookie_name:string -> secure:bool -> string

module Codec : sig
  type codec
  type decode_error = [ `Malformed | `Tampered | `Expired ]

  val create :
    key_material:string ->
    ?previous_keys:string list ->
    cookie_name:string ->
    ttl_s:int ->
    unit ->
    codec
  (** Requires [String.length key_material >= 32] (and [>= 32] for each entry in
      [previous_keys]); raises [Invalid_argument] otherwise. *)

  val encode :
    codec ->
    now_s:float ->
    ?ttl_s:int ->
    ?created_at:float ->
    t ->
    (string, [ `Cookie_too_large of int ]) result

  val decode : codec -> now_s:float -> string -> (t, decode_error) result

  val pp : Format.formatter -> codec -> unit
  (** Always prints ["<REDACTED>"]. *)
end

module Store : sig
  type persist_error = [ `Cookie_too_large of int | `Store_error of string ]

  type store = {
    backend_name : string;
    cookie_name : string;
    ttl_s : int;
    load_or_create :
      clock:float Eio.Time.clock_ty Eio.Resource.t ->
      cookie_value:string option ->
      t;
    persist :
      clock:float Eio.Time.clock_ty Eio.Resource.t ->
      t ->
      (string, persist_error) result;
  }

  type nonrec t = store

  val cookie_aead : codec:Codec.codec -> ttl_s:int -> cookie_name:string -> t
  val in_memory : ?cookie_name:string -> ?ttl_s:int -> unit -> t
end

(**/**)

module Internal : sig
  val fresh_at : now_s:float -> t
  val clone : t -> t
  val clone_as_loaded : t -> t

  val rehydrate :
    id:string ->
    csrf_secret:string ->
    principal:Principal.t option ->
    data:(string * string) list ->
    flash:Flash.t ->
    errors:(string * Field_errors.t) list ->
    created_at_s:float ->
    remember_me:bool ->
    t

  val payload_to_yojson : t -> Yojson.Safe.t

  val payload_of_yojson :
    default_created_at_s:float ->
    Yojson.Safe.t ->
    ( float
      * bool
      * (string * string) list
      * Flash.t
      * (string * Field_errors.t) list,
      string )
    result
end
