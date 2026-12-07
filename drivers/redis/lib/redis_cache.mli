(** Multi-instance Redis/Valkey cache driver implementing
    [Camavel.Cache.Driver.S] with per-process single-flight coalescing, atomic
    Lua [INCRBY] + [PEXPIRE], and namespace-scoped [SCAN]/[UNLINK] flushes. *)

(** {1 Types and operations} *)

type t

val create : ?prefix:string -> Redis_client.t -> t
val driver_name : string
val locality : Camavel.Cache.locality
val to_cache : t -> Camavel.Cache.t
