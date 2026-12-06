(** Cryptographically random 256-bit password reset tokens stored as SHA-256
    digests with single-use expiry enforcement. *)

(** {1 Types and operations} *)

type raw_token
(** 32 bytes (256 bits) from [Mirage_crypto_rng.generate 32], encoded as a
    43-character unpadded URL-safe Base64 string. *)

val expose_for_url : raw_token -> string
val parse_raw_token : string -> (raw_token, [ `Malformed_token ]) result

val token_hash_sha256 : raw_token -> string
(** Lowercase 64-character hex SHA-256 digest stored in
    [password_reset_tokens.token_hash]. *)

val pp_raw_token : Format.formatter -> raw_token -> unit
(** Always prints ["<REDACTED>"]. *)

type issued = {
  token_id : string;
  user_id : Camavel_shared.Id.User_id.t;
  raw_token : raw_token;
  expires_at : Ptime.t;
}

val default_ttl_s : int
(** Equal to [3_600] (60 minutes). *)

val issue_tx :
  Camavel_db.Tx.t ->
  now:Ptime.t ->
  ?ttl_s:int ->
  user_id:Camavel_shared.Id.User_id.t ->
  unit ->
  issued
(** Marks any prior unconsumed reset tokens for [user_id] as consumed at [now],
    generates a fresh 256-bit [raw_token], inserts its [token_hash_sha256] into
    [password_reset_tokens], and returns [issued]. *)

val verify_and_consume_tx :
  Camavel_db.Tx.t ->
  now:Ptime.t ->
  string ->
  (Camavel_shared.Id.User_id.t, [ `Invalid_or_expired_token ]) result
(** Parses [raw_token] (running a constant-shape dummy SHA-256 and [Eqaf.equal]
    check if malformed), queries [password_reset_tokens] by [token_hash],
    performs an explicit constant-time [Eqaf.equal] digest check (comparing
    against a 64-byte dummy digest when absent), verifies [consumed_at IS NULL]
    and [expires_at > now], and executes an atomic conditional update
    [UPDATE password_reset_tokens SET consumed_at = ? WHERE id = ? AND
     consumed_at IS NULL AND expires_at > ?]. Returns
    [Error `Invalid_or_expired_token] if 0 rows were updated. *)

val prune_expired_or_consumed : Camavel_db.Pool.t -> now:Ptime.t -> int
val ensure_registered : unit -> unit
