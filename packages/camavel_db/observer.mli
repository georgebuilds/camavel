type query_event = {
  query_name : string;
  dialect : Dialect.t;
  duration_ms : float;
  in_transaction : bool;
}

val with_observer : (query_event -> unit) -> (unit -> 'a) -> 'a
(** Installs a fiber-scoped observer via [Eio.Fiber.with_binding]. Nested
    observers chain to any outer observer before invoking the inner callback so
    nested query counters compose deterministically. *)

val emit : query_event -> unit
