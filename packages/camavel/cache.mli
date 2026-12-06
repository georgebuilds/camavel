type t = {
  driver_name : string;
  get : key:string -> string option;
  put : key:string -> ttl_s:float -> string -> unit;
  remember : key:string -> ttl_s:float -> (unit -> string) -> string;
  forget : key:string -> unit;
  flush : unit -> unit;
  increment : key:string -> ?by:int64 -> ttl_s:float -> int64;
}

val in_memory :
  clock:float Eio.Time.clock_ty Eio.Resource.t -> ?max_entries:int -> unit -> t
(** Fiber-safe process-local cache protected by [Eio.Mutex.t]. Reads
    [Eio.Time.now clock] on every operation and evicts expired keys lazily plus
    LRU overflow when [max_entries] (default [4096]) is exceeded. *)
