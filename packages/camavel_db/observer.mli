(** Fiber-scoped SQL query observation hooks used for telemetry and N+1 query
    ceiling assertions. *)

(** {1 Types and operations} *)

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

type query_outcome = Succeeded | Failed of string | Cancelled

type telemetry_query_event = {
  query_name : string;
  op : string;
  dialect : Dialect.t;
  duration_ms : float;
  in_transaction : bool;
  tx_id : int64 option;
  outcome : query_outcome;
  trace_context : Trace_context.t option;
}

val set_telemetry_hook : (telemetry_query_event -> unit) option -> unit
(** Installs or clears the process-wide [Atomic.t] database telemetry callback.
*)

val emit_telemetry : telemetry_query_event -> unit
