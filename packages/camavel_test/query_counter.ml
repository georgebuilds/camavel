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

let () =
  Printexc.register_printer (function
    | Query_budget_exceeded { label; max_queries; actual_queries; queries } ->
        let trace =
          queries
          |> List.map (fun q -> Printf.sprintf "#%d %s" q.index q.query_name)
          |> String.concat ", "
        in
        Some
          (Printf.sprintf
             "Camavel_test.Query_counter.Query_budget_exceeded(%s: %d > max \
              %d; queries=[%s])"
             label actual_queries max_queries trace)
    | _ -> None)

let rec push_atomic cell item =
  let cur = Atomic.get cell in
  if not (Atomic.compare_and_set cell cur (item :: cur)) then
    push_atomic cell item

let with_counter body =
  let recorded_rev : Camavel_db.Observer.query_event list Atomic.t =
    Atomic.make []
  in
  let result =
    Camavel_db.Observer.with_observer
      (fun ev -> push_atomic recorded_rev ev)
      body
  in
  let events = List.rev (Atomic.get recorded_rev) in
  let queries =
    List.mapi
      (fun i (ev : Camavel_db.Observer.query_event) ->
        {
          index = i + 1;
          query_name = ev.query_name;
          dialect = ev.dialect;
          duration_ms = ev.duration_ms;
          in_transaction = ev.in_transaction;
        })
      events
  in
  let tx_query_count =
    List.fold_left
      (fun acc q -> if q.in_transaction then acc + 1 else acc)
      0 queries
  in
  let total_count = List.length queries in
  let pool_query_count = total_count - tx_query_count in
  (result, { total_count; tx_query_count; pool_query_count; queries })

let with_max_queries ?(label = "query_budget") ~max body =
  let value, summary = with_counter body in
  if summary.total_count > max then
    raise
      (Query_budget_exceeded
         {
           label;
           max_queries = max;
           actual_queries = summary.total_count;
           queries = summary.queries;
         })
  else value
