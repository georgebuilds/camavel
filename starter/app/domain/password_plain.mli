(* MIT License. Abstract plaintext password domain type with redacted formatting. *)

type t
(** Abstract plaintext password validated at the request boundary. Does not
    expose [to_string] or a [Camavel_shared.Contract.t] codec so plaintext
    passwords cannot be serialized into logs, JSON, or Inertia props. *)

val min_chars : int
val max_chars : int
val max_bytes : int

val parse : string -> (t, string) result
(** Preserves internal and leading/trailing spaces verbatim (per NIST SP
    800-63B), validates UTF-8 encoding, rejects NUL bytes, and enforces [8..128]
    Unicode scalar characters and [<= 1024] UTF-8 bytes so oversized inputs
    cannot stall Argon2id workers. *)

val validate : ?field:string -> string option -> t Camavel.Validation.t

val validate_confirmed :
  ?field:string ->
  ?confirmation_field:string ->
  password:string option ->
  confirmation:string option ->
  unit ->
  t Camavel.Validation.t

val expose_for_hashing : t -> string
(** Explicit low-level accessor reserved strictly for [Camavel.Auth.Password]
    running on [Eio.Executor_pool.t]. *)

val pp : Format.formatter -> t -> unit
(** Always prints ["<REDACTED>"]. *)
