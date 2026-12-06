(** SQL query counter and upper-bound assertion helpers preventing N+1 query
    regressions in test suites. *)

(** {1 Types and operations} *)

type recorded_query = {
  index : int;
  query_name : string;
  dialect : Camavel_db.Dialect.t;
  duration_ms : float;
  in_transaction : bool;
}

type summary = {
  total_count : int;
  tx_query_count : int;
  pool_query_count : int;
  queries : recorded_query list;
}

exception
  Query_budget_exceeded of {
    label : string;
    max_queries : int;
    actual_queries : int;
    queries : recorded_query list;
  }

val with_counter : (unit -> 'a) -> 'a * summary

val with_max_queries : ?label:string -> max:int -> (unit -> 'a) -> 'a
(** Executes the callback while counting SQL statements on the current fiber and
    any child fibers spawned under it. Raises [Query_budget_exceeded] with a
    numbered query trace if [total_count > max]. *)
