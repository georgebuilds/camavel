(** Validated RFC 5322 email address smart constructor. *)

(** {1 Types and operations} *)

type raw = { name : string option; email : string }
type t

val make :
  ?name:string -> string -> (t, [ `Invalid_recipient of string ]) result
(** Validates [email] (length 3..254, single ['@'], RFC 5322 unquoted local-part
    1..64 bytes without leading/trailing/consecutive dots, domain labels
    [A-Za-z0-9-] separated by ['.'], and zero ['\r'], ['\n'], ['\x00'], spaces,
    or C0/DEL control bytes) and optional [name] (trimmed <= 255 bytes, zero
    ['\r'], ['\n'], ['\x00'], or control bytes). *)

val of_raw : raw -> (t, [ `Invalid_recipient of string ]) result
val to_raw : t -> raw
val email : t -> string
val name : t -> string option

val format_rfc5322 : t -> string
(** Formats ["\"Escaped Name\" <user@domain>"] (escaping ['\\'] and ['"']) when
    [name] is [Some _], or ["user@domain"] when [name] is [None]. *)

val contract : t Camavel_shared.Contract.t
val equal : t -> t -> bool
val pp : Format.formatter -> t -> unit
