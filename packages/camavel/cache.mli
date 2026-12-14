(** Process-local and SQL-shared key-value cache abstractions with TTL
    expiration and cache-aside helpers. *)

(** {1 Types and operations} *)

type locality = Process_local | Shared_multi_instance

type t = {
  driver_name : string;
  get : key:string -> string option;
  put : key:string -> ttl_s:float -> string -> unit;
  remember : key:string -> ttl_s:float -> (unit -> string) -> string;
  forget : key:string -> unit;
  flush : unit -> unit;
  increment : key:string -> ?by:int64 -> ttl_s:float -> int64;
}

val locality : t -> locality
(** Returns [Shared_multi_instance] for ["sql_shared"], ["tiered_sql_shared"],
    and external distributed drivers registered via {!Driver.make} (such as
    ["redis"] and ["tiered_redis"]), and [Process_local] for ["in_memory"] or
    custom single-process stores. *)

module Driver : sig
  module type S = sig
    type driver

    val driver_name : string
    val locality : locality
    val to_cache : driver -> t
  end

  val make :
    driver_name:string ->
    locality:locality ->
    get:(key:string -> string option) ->
    put:(key:string -> ttl_s:float -> string -> unit) ->
    remember:(key:string -> ttl_s:float -> (unit -> string) -> string) ->
    forget:(key:string -> unit) ->
    flush:(unit -> unit) ->
    increment:(key:string -> ?by:int64 -> ttl_s:float -> int64) ->
    t
  (** Registers [locality] in a mutex-guarded [Ephemeron.K1] keyed on [t] so
      [Cache.locality t] returns [Shared_multi_instance] for ["redis"],
      ["tiered_redis"], and custom distributed drivers without altering
      [Cache.t] record fields. [Cache.Tiered.make] inherits [locality l2] and
      sets [driver_name = "tiered_" ^ l2.driver_name]. *)
end

val validate_key : ?prefix:string -> string -> string
(** Validates a non-empty key free of NUL and control bytes ([0x00..0x1F],
    [0x7F]), prepends optional [prefix ^ ":"], and enforces total byte length in
    [1..512]. Raises [Invalid_argument] on invalid keys. *)

module Single_flight : sig
  type 'a group

  val create : unit -> 'a group

  val run : 'a group -> key:string -> (unit -> 'a) -> 'a
  (** Coalesces concurrent Eio fibers requesting the same [key] into a single
      in-flight execution producing a value of type ['a]. If the leading fiber
      raises [Eio.Cancel.Cancelled], leadership transfers cleanly to the next
      waiting uncancelled fiber while the cancelled fiber re-raises its own
      cancellation. Non-cancellation exceptions propagate to current waiters
      without caching and clear the in-flight slot immediately. *)
end

module Memory : sig
  type stats = {
    entries : int;
    max_entries : int;
    hits : int64;
    misses : int64;
    evictions : int64;
  }

  type handle

  val create :
    clock:float Eio.Time.clock_ty Eio.Resource.t ->
    ?prefix:string ->
    ?max_entries:int ->
    unit ->
    handle
  (** Bounded process-local LRU+TTL store ([driver_name = "in_memory"],
      [locality = Process_local], default [max_entries = 4096]) equipped with
      [Single_flight.group] on [remember]. Non-positive [ttl_s <= 0.0] deletes
      [key] immediately without storing. *)

  val service : handle -> t
  val stats : handle -> stats
  val prune_expired : handle -> int
end

val in_memory :
  clock:float Eio.Time.clock_ty Eio.Resource.t -> ?max_entries:int -> unit -> t
(** Convenience alias returning
    [Memory.service (Memory.create ~clock ?max_entries ())], preserving source
    compatibility with existing callers. *)

module Sql : sig
  val register_queries : unit -> unit

  val make :
    clock:float Eio.Time.clock_ty Eio.Resource.t ->
    ?prefix:string ->
    Camavel_db.Pool.t ->
    t
  (** Multi-instance shared cache ([driver_name = "sql_shared"],
      [locality = Shared_multi_instance]) backed by [cache_entries] with
      per-process [Single_flight.group] fiber coalescing on [remember]. Stores
      raw strings as [{"k":"raw","v":"..."}], typed contracts via [Typed] as
      [{"k":"contract","c":"<schema>","v":...}], and counters via atomic
      single-statement SQL upserts as [{"k":"int64","v":N}]. *)

  val prune_expired : ?now:Ptime.t -> Camavel_db.Pool.t -> int
  (** Deletes rows where [expires_at <= now] and returns the deleted row count.
  *)
end

module Tiered : sig
  val make : l1:t -> l2:t -> l1_max_ttl_s:float -> t
  (** Explicit two-tier read-through cache
      ([driver_name = "tiered_" ^ l2.driver_name], inheriting [locality l2]):
      populates [l1] with [min ttl_s l1_max_ttl_s] so cross-instance staleness
      is strictly bounded by [l1_max_ttl_s], writes through to both [l2] and
      [l1] on [put], deletes from both on [forget], and delegates [increment]
      directly to [l2] for multi-instance atomicity. *)
end

module Typed : sig
  type decode_failure =
    [ `Invalid_envelope of string
    | `Contract_mismatch of Camavel_http.Contract_yojson.decode_error list ]

  val get_strict :
    t ->
    key:string ->
    'a Camavel_shared.Contract.t ->
    ('a option, decode_failure) result

  val get : t -> key:string -> 'a Camavel_shared.Contract.t -> 'a option
  (** Decodes [key] using [Contract.t]. When a stored payload fails JSON or
      contract decoding (for example, after a deploy evolves a cached record's
      schema), calls [t.forget ~key] to evict the stale entry and returns
      [None]. *)

  val put :
    t -> key:string -> ttl_s:float -> 'a Camavel_shared.Contract.t -> 'a -> unit

  val remember :
    t ->
    key:string ->
    ttl_s:float ->
    'a Camavel_shared.Contract.t ->
    (unit -> 'a) ->
    'a
  (** Combines single-flight fiber coalescing with [Contract.t] round-trip
      encoding and self-healing schema-mismatch eviction. *)

  val forget : t -> key:string -> unit
  val pp_decode_failure : Format.formatter -> decode_failure -> unit
end
