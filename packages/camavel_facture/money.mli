(** Exact integer minor-unit money and ISO-4217 currency primitives.

    Amounts are represented strictly as signed 64-bit integer minor units paired
    with a validated 3-letter lowercase currency code so floating-point rounding
    and cross-currency arithmetic are rejected by construction. *)

(** {1 ISO-4217 currencies} *)

module Currency : sig
  type t

  val of_string : string -> (t, string) result
  (** Parses a 3-letter ASCII ISO-4217 code and normalizes it to lowercase. *)

  val of_string_exn : string -> t
  val to_string : t -> string

  val is_zero_decimal : t -> bool
  (** [true] for zero-decimal currencies such as ["jpy"] and ["krw"]. *)

  val usd : t
  val eur : t
  val gbp : t
  val cad : t
  val aud : t
  val jpy : t
  val equal : t -> t -> bool
  val compare : t -> t -> int
  val pp : Format.formatter -> t -> unit
end

(** {1 Minor-unit amounts} *)

type t = private { amount_minor : int64; currency : Currency.t }

type arithmetic_error =
  [ `Currency_mismatch of Currency.t * Currency.t | `Overflow ]

val make : amount_minor:int64 -> currency:Currency.t -> t
val zero : Currency.t -> t
val usd_cents : int64 -> t
val amount_minor : t -> int64
val currency : t -> Currency.t
val is_zero : t -> bool
val is_negative : t -> bool
val add : t -> t -> (t, arithmetic_error) result
val sub : t -> t -> (t, arithmetic_error) result
val equal : t -> t -> bool
val compare : t -> t -> int

val format_display : t -> string
(** Formats an amount for UI display, e.g. ["$29.00 USD"] or ["500 JPY"]. *)

val pp : Format.formatter -> t -> unit
val pp_arithmetic_error : Format.formatter -> arithmetic_error -> unit
