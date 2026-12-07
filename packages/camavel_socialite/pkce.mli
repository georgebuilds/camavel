(** RFC 7636 PKCE S256 code verifier/challenge generation, CSPRNG token helpers,
    and constant-time string comparison. *)

(** {1 Types and operations} *)

type t = {
  code_verifier : Camavel_http.Secret.t;
  code_challenge : string;
  challenge_method : string;
}

val s256_challenge : string -> string
(** Computes [BASE64URL-ENCODE(SHA256(ASCII(verifier)))] with no padding,
    matching RFC 7636 Section 4.2. *)

val verify_s256 : verifier:string -> challenge:string -> bool
(** Constant-time verification that [s256_challenge verifier] matches
    [challenge]. *)

val random_token : ?bytes:int -> unit -> string
(** Generates a URL-safe unpadded Base64 CSPRNG token from [bytes] random bytes
    (defaults to [32], giving 256 bits of entropy). Raises [Invalid_argument]
    when [bytes < 16 || bytes > 128]. *)

val generate : ?verifier_bytes:int -> unit -> t
(** Generates a fresh RFC 7636 S256 PKCE pair. [verifier_bytes] defaults to [32]
    (producing a 43-character URL-safe verifier) and must satisfy
    [32 <= verifier_bytes && verifier_bytes <= 96] so the encoded verifier stays
    within RFC 7636's 43..128 character range. Raises [Invalid_argument]
    otherwise. *)

val constant_time_equal : string -> string -> bool
(** Constant-time string comparison checking length equality and [Eqaf.equal].
*)

val pp : Format.formatter -> t -> unit
(** Pretty-prints a PKCE pair while redacting [code_verifier]. *)
