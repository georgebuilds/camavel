(** RFC 7636 PKCE S256 verifier/challenge generation and constant-time token
    verification. *)

(** {1 Types and operations} *)

type pair = {
  code_verifier : Camavel.Secret.t;
  code_challenge : string;
  challenge_method : string;  (** Always ["S256"]. *)
}

val generate : unit -> pair
(** Generates 32 random bytes from [Mirage_crypto_rng], base64url-unpadded (43
    chars), and computes [base64url_nopad(SHA256(code_verifier))]. *)

val compute_s256_challenge : string -> string

val random_token : ?bytes:int -> unit -> string
(** Default [32] bytes -> 43-char base64url. *)

val constant_time_equal : string -> string -> bool
(** Delegates to [Eqaf.equal]. *)
