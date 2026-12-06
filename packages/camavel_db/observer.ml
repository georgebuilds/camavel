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
