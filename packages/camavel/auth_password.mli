(** OWASP Argon2id v1.3 password hashing and constant-time verification
    offloaded onto [Eio.Executor_pool.t]. *)

(** {1 Types and operations} *)

type encoded_hash = private string
(** PHC-formatted Argon2id v1.3 string:
    ["$argon2id$v=19$m=19456,t=2,p=1$<b64_unpadded_salt>$<b64_unpadded_tag>"].
*)

type cost = {
  m_cost_kib : int;  (** Memory cost in KiB; must be [>= 1024]. *)
  t_cost : int;  (** Time iterations; must be [>= 1]. *)
  parallelism : int;  (** Lanes / threads per hash; must be [>= 1]. *)
  hash_len : int;  (** Derived tag bytes; default [32]. *)
  salt_len : int;  (** CSPRNG salt bytes; must be [>= 16], default [16]. *)
}

val owasp_production : cost
(** OWASP Password Storage Cheat Sheet default:
    [{ m_cost_kib = 19_456; t_cost = 2; parallelism = 1; hash_len = 32; salt_len
     = 16 }]. *)

val validate_cost : cost -> (cost, string) result

type too_short_detail = { min_bytes : int; actual_bytes : int }
type too_long_detail = { max_bytes : int; actual_bytes : int }

type plain_error =
  [ `Too_short of too_short_detail
  | `Too_long of too_long_detail
  | `Contains_null_byte ]

val min_password_bytes : int
(** Default minimum UTF-8 byte length: [12]. *)

val max_password_bytes : int
(** Default maximum UTF-8 byte length: [128] (prevents multi-megabyte inputs
    from saturating worker domains; preserves all Unicode characters and spaces
    without silent truncation). *)

val validate_plain :
  ?min_bytes:int -> ?max_bytes:int -> string -> (string, plain_error) result

type error =
  [ `Invalid_cost of string
  | `Malformed_phc
  | `Unsupported_algorithm of string
  | `Unsupported_version of int
  | `Crypto_failure of string ]

val of_phc_string : string -> (encoded_hash, error) result
val to_phc_string : encoded_hash -> string

val pp_encoded_hash : Format.formatter -> encoded_hash -> unit
(** Prints ["<ARGON2ID_HASH>"] so password hashes are redacted in debug logs. *)

val hash :
  pool:Eio.Executor_pool.t ->
  ?cost:cost ->
  string ->
  (encoded_hash, [ `Plain of plain_error | error ]) result
(** Validates plaintext bounds, draws [cost.salt_len] (16) bytes from
    [Mirage_crypto_rng.generate], and executes Argon2id derivation inside
    [Eio.Executor_pool.submit_exn pool ~weight:1.0] so the calling Eio fiber
    suspends without blocking the event loop. *)

val rehash_verified :
  pool:Eio.Executor_pool.t ->
  ?cost:cost ->
  string ->
  (encoded_hash, [ `Plain of plain_error | error ]) result
(** Hashes an already-verified plaintext password during transparent login
    upgrades (such as legacy hash migration or weaker Argon2id costs). Preserves
    [max_password_bytes] and NUL-byte checks while permitting existing passwords
    as short as [1] byte so migrated accounts are not stranded on legacy hashes.
*)

val verify :
  pool:Eio.Executor_pool.t -> encoded:string -> string -> (bool, error) result
(** Parses PHC parameters and salt from [encoded], rejects inputs exceeding
    [max_password_bytes] after running a bounded dummy derivation, derives the
    candidate raw tag inside [Eio.Executor_pool.submit_exn pool ~weight:1.0]
    using the stored [m], [t], [p], and salt, and compares raw tags of matching
    length in constant time with [Eqaf.equal]. *)

val make_dummy_hash :
  pool:Eio.Executor_pool.t -> ?cost:cost -> unit -> encoded_hash
(** Computes one random-keyed PHC hash at service startup for
    [verify_user_or_dummy]. *)

val verify_user_or_dummy :
  pool:Eio.Executor_pool.t ->
  dummy_hash:encoded_hash ->
  stored_hash:string option ->
  string ->
  bool
(** When [stored_hash] is [Some h], verifies against [h]; when [stored_hash] is
    [None], executes a full [Executor_pool] Argon2id verification against
    [dummy_hash] and returns [false] so unknown-account sign-in responses match
    registered-account timing. *)

val needs_rehash : ?target_cost:cost -> string -> bool
(** Pure check returning [true] if [encoded] is malformed, is not [argon2id]
    version [19], or has [m_cost_kib < target.m_cost_kib],
    [t_cost < target.t_cost], [parallelism <> target.parallelism], or
    [hash_len < target.hash_len]. *)

val last_worker_domain_id_for_test : unit -> int option
(** Records [(Domain.self () :> int)] from the most recent [Executor_pool] job
    so concurrency tests assert worker-domain execution deterministically. *)

val pp_plain_error : Format.formatter -> plain_error -> unit
val pp_error : Format.formatter -> error -> unit
