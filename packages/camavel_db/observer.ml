type query_event = {
  query_name : string;
  dialect : Dialect.t;
  duration_ms : float;
  in_transaction : bool;
}

let observer_key : (query_event -> unit) Eio.Fiber.key = Eio.Fiber.create_key ()

let get_current () =
  try Eio.Fiber.get observer_key with Stdlib.Effect.Unhandled _ -> None

let with_observer fn body =
  let combined =
    match get_current () with
    | None -> fn
    | Some outer ->
        fun ev ->
          outer ev;
          fn ev
  in
  Eio.Fiber.with_binding observer_key combined body

let emit ev = match get_current () with None -> () | Some fn -> fn ev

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

let telemetry_hook : (telemetry_query_event -> unit) option Atomic.t =
  Atomic.make None

let set_telemetry_hook hook = Atomic.set telemetry_hook hook

let emit_telemetry ev =
  match Atomic.get telemetry_hook with
  | None -> ()
  | Some fn -> (
      try fn ev with Eio.Cancel.Cancelled _ as exn -> raise exn | _ -> ())
