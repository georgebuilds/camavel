(** RFC 9562 CSPRNG UUIDv7 generator backed by [Mirage_crypto_rng] and
    [Eio.Time.clock]. *)

(** {1 API} *)

val generate_string :
  clock:float Eio.Time.clock_ty Eio.Resource.t -> unit -> string
(** Generates a canonical RFC 9562 UUIDv7 string
    ([xxxxxxxx-xxxx-7xxx-yxxx-xxxxxxxxxxxx]) with a 48-bit millisecond timestamp
    from [clock] and 74 CSPRNG bits from [Mirage_crypto_rng]. *)

val generate_user_id :
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  unit ->
  Camavel_shared.Ids.User_id.t

val generate_post_id :
  clock:float Eio.Time.clock_ty Eio.Resource.t ->
  unit ->
  Camavel_shared.Ids.Post_id.t
