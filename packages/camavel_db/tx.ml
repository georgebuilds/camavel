type state =
  | Open_idle
  | In_flight of { op : string }
  | Committing
  | Rolling_back
  | Closed
  | Poisoned of string

type t = {
  id : int64;
  pool : Pool.t;
  conn : Caqti_eio.connection;
  poison_slot : bool ref;
  mutable state : state;
  mutable next_savepoint : int;
  mutable statement_error : (string option * Caqti_error.t) option;
}

type isolation = [ `Read_committed | `Repeatable_read | `Serializable ]
type sqlite_mode = [ `Deferred | `Immediate ]

let next_tx_id = Atomic.make 1L

let rec alloc_tx_id () =
  let cur = Atomic.get next_tx_id in
  let nxt = Int64.add cur 1L in
  if Atomic.compare_and_set next_tx_id cur nxt then cur else alloc_tx_id ()

let dialect tx = Pool.dialect tx.pool
let id tx = tx.id

let is_active_in_fiber () =
  try Option.is_some (Eio.Fiber.get Pool.Internal.active_tx_key)
  with Stdlib.Effect.Unhandled _ -> false

let contains_substring haystack needle =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 then true
  else if nlen > hlen then false
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub haystack i nlen = needle then true
      else loop (i + 1)
    in
    loop 0

let enter_tx_op (tx : t) ~op =
  match tx.state with
  | Closed | Poisoned _ -> raise (Error.Tx_closed { tx_id = tx.id; op })
  | In_flight { op = active_op } ->
      raise (Error.Tx_concurrent_use { tx_id = tx.id; op; active_op })
  | Committing ->
      raise
        (Error.Tx_concurrent_use { tx_id = tx.id; op; active_op = "COMMIT" })
  | Rolling_back ->
      raise
        (Error.Tx_concurrent_use { tx_id = tx.id; op; active_op = "ROLLBACK" })
  | Open_idle -> tx.state <- In_flight { op }

let run_call ?(emit_observer = true) (tx : t) ~op ?name
    (call : (module Caqti_eio.CONNECTION) -> ('a, [< Caqti_error.t ]) result) :
    'a =
  enter_tx_op tx ~op;
  let (module C : Caqti_eio.CONNECTION) = tx.conn in
  let t0 = if emit_observer then Unix.gettimeofday () else 0.0 in
  let query_name = Option.value name ~default:op in
  let dialect = Pool.dialect tx.pool in
  let emit ~outcome =
    if emit_observer then (
      let duration_ms =
        Float.max 0.0 ((Unix.gettimeofday () -. t0) *. 1000.0)
      in
      (match outcome with
      | Observer.Succeeded | Observer.Failed _ ->
          Observer.emit
            { Observer.query_name; dialect; duration_ms; in_transaction = true }
      | Observer.Cancelled -> ());
      Observer.emit_telemetry
        {
          Observer.query_name;
          op;
          dialect;
          duration_ms;
          in_transaction = true;
          tx_id = Some tx.id;
          outcome;
          trace_context = Trace_context.current ();
        })
  in
  match call (module C) with
  | Ok v ->
      tx.state <- Open_idle;
      emit ~outcome:Observer.Succeeded;
      v
  | Error err ->
      tx.state <- Open_idle;
      if dialect = Dialect.Postgres && Option.is_none tx.statement_error then
        tx.statement_error <- Some (name, (err :> Caqti_error.t));
      emit ~outcome:(Observer.Failed (Caqti_error.show err));
      Error.raise_caqti ?query_name:name err
  | exception (Eio.Cancel.Cancelled _ as exn) ->
      tx.state <- Poisoned "cancelled_in_flight";
      tx.poison_slot := true;
      emit ~outcome:Observer.Cancelled;
      raise exn
  | exception exn ->
      tx.state <- Poisoned "unexpected_exception_in_flight";
      tx.poison_slot := true;
      emit ~outcome:(Observer.Failed (Printexc.to_string exn));
      raise exn

let rollback_tx_protected (tx : t) =
  Eio.Cancel.protect (fun () ->
      match tx.state with
      | Closed -> ()
      | Poisoned _ -> tx.poison_slot := true
      | In_flight _ | Committing | Rolling_back ->
          tx.state <- Poisoned "desynced_on_rollback";
          tx.poison_slot := true
      | Open_idle -> (
          tx.state <- Rolling_back;
          let cfg = Pool.Internal.config tx.pool in
          let rb_res =
            try
              Eio.Time.with_timeout (Pool.Internal.clock tx.pool)
                cfg.rollback_timeout_s (fun () ->
                  Ok (Pool.Internal.exec_oneshot tx.conn "ROLLBACK"))
            with _ -> Error `Timeout
          in
          match rb_res with
          | Ok (Ok ()) -> tx.state <- Closed
          | Ok (Error _) | Error `Timeout ->
              tx.state <- Poisoned "rollback_failed_or_timed_out";
              tx.poison_slot := true))

let begin_sql (dialect : Dialect.t) ~isolation ~sqlite_mode =
  match dialect with
  | Dialect.Postgres -> (
      match isolation with
      | None | Some `Read_committed -> "BEGIN"
      | Some `Repeatable_read -> "BEGIN ISOLATION LEVEL REPEATABLE READ"
      | Some `Serializable -> "BEGIN ISOLATION LEVEL SERIALIZABLE")
  | Dialect.Sqlite -> (
      match sqlite_mode with
      | Some `Deferred -> (
          match isolation with
          | Some `Serializable -> "BEGIN IMMEDIATE"
          | _ -> "BEGIN")
      | None | Some `Immediate -> "BEGIN IMMEDIATE")

let transaction ?isolation ?sqlite_mode (pool : Pool.t)
    (callback : t -> ('a, 'e) result) : ('a, 'e) result =
  Pool.Internal.check_nested_guard pool
    ~attempted_op:"Camavel_db.Tx.transaction";
  Pool.Internal.with_slot pool (fun conn poison_slot ->
      let tx_id = alloc_tx_id () in
      let start_sql = begin_sql (Pool.dialect pool) ~isolation ~sqlite_mode in
      (match Pool.Internal.exec_oneshot conn start_sql with
      | Ok () -> ()
      | Error err ->
          poison_slot := true;
          Error.raise_caqti ~query_name:"BEGIN" err
      | exception exn ->
          poison_slot := true;
          raise exn);
      Pool.Internal.incr_active_txs pool;
      let tx =
        {
          id = tx_id;
          pool;
          conn;
          poison_slot;
          state = Open_idle;
          next_savepoint = 0;
          statement_error = None;
        }
      in
      Fun.protect
        ~finally:(fun () ->
          Pool.Internal.decr_active_txs pool;
          match tx.state with
          | Closed -> ()
          | Poisoned _ -> poison_slot := true
          | _ -> rollback_tx_protected tx)
        (fun () ->
          let cb_res =
            try
              Eio.Fiber.with_binding Pool.Internal.active_tx_key tx_id
                (fun () -> callback tx)
            with exn ->
              rollback_tx_protected tx;
              raise exn
          in
          match cb_res with
          | Error _ as err_res ->
              rollback_tx_protected tx;
              err_res
          | Ok v -> (
              match tx.state with
              | Open_idle -> (
                  (match tx.statement_error with
                  | None -> ()
                  | Some (name, err) -> (
                      (* Client decoding failures leave the transaction usable.
                         A failed server transaction refuses a savepoint. *)
                      match
                        Pool.Internal.exec_oneshot conn
                          "SAVEPOINT camavel_commit_check"
                      with
                      | Ok () -> ()
                      | Error _ ->
                          rollback_tx_protected tx;
                          Error.raise_caqti ?query_name:name err));
                  tx.state <- Committing;
                  match Pool.Internal.exec_oneshot conn "COMMIT" with
                  | Ok () ->
                      tx.state <- Closed;
                      Ok v
                  | Error err ->
                      tx.state <- Poisoned "commit_error";
                      poison_slot := true;
                      raise
                        (Error.Uncertain_commit
                           {
                             tx_id;
                             cause =
                               Error.Db_error
                                 {
                                   caqti_error = (err :> Caqti_error.t);
                                   cause = Error.extract_cause err;
                                   query_name = Some "COMMIT";
                                 };
                           })
                  | exception (Eio.Cancel.Cancelled _ as exn) ->
                      tx.state <- Poisoned "commit_cancelled";
                      poison_slot := true;
                      raise exn
                  | exception exn ->
                      tx.state <- Poisoned "commit_exception";
                      poison_slot := true;
                      raise (Error.Uncertain_commit { tx_id; cause = exn }))
              | Closed | Poisoned _ ->
                  poison_slot := true;
                  raise (Error.Tx_closed { tx_id; op = "COMMIT" })
              | In_flight { op = active_op } ->
                  poison_slot := true;
                  raise
                    (Error.Tx_concurrent_use { tx_id; op = "COMMIT"; active_op })
              | Committing | Rolling_back ->
                  poison_slot := true;
                  raise (Error.Tx_closed { tx_id; op = "COMMIT" }))))

let savepoint (tx : t) (f : t -> ('a, 'e) result) : ('a, 'e) result =
  let previous_error = tx.statement_error in
  tx.next_savepoint <- tx.next_savepoint + 1;
  let sp = Printf.sprintf "sp_%d" tx.next_savepoint in
  run_call ~emit_observer:false tx ~op:("SAVEPOINT " ^ sp) ~name:"SAVEPOINT"
    (fun _ -> Pool.Internal.exec_oneshot tx.conn ("SAVEPOINT " ^ sp));
  let rollback_sp () =
    Eio.Cancel.protect (fun () ->
        match tx.state with
        | Open_idle ->
            tx.state <- Rolling_back;
            let cfg = Pool.Internal.config tx.pool in
            let ok =
              try
                match
                  Eio.Time.with_timeout (Pool.Internal.clock tx.pool)
                    cfg.rollback_timeout_s (fun () ->
                      match
                        Pool.Internal.exec_oneshot tx.conn
                          ("ROLLBACK TO SAVEPOINT " ^ sp)
                      with
                      | Error _ -> Ok false
                      | Ok () -> (
                          match
                            Pool.Internal.exec_oneshot tx.conn
                              ("RELEASE SAVEPOINT " ^ sp)
                          with
                          | Ok () -> Ok true
                          | Error _ -> Ok false))
                with
                | Ok true -> true
                | _ -> false
              with _ -> false
            in
            if ok then (
              tx.statement_error <- previous_error;
              tx.state <- Open_idle)
            else (
              tx.state <- Poisoned "savepoint_rollback_failed";
              tx.poison_slot := true)
        | _ ->
            tx.state <- Poisoned "savepoint_desynced";
            tx.poison_slot := true)
  in
  match f tx with
  | Ok v ->
      run_call ~emit_observer:false tx ~op:("RELEASE SAVEPOINT " ^ sp)
        ~name:"RELEASE SAVEPOINT" (fun _ ->
          Pool.Internal.exec_oneshot tx.conn ("RELEASE SAVEPOINT " ^ sp));
      Ok v
  | Error _ as err ->
      rollback_sp ();
      err
  | exception exn ->
      rollback_sp ();
      raise exn

let is_ident_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true
  | _ -> false

let contains_exact_identifier haystack ident =
  let hlen = String.length haystack in
  let ilen = String.length ident in
  if ilen = 0 || ilen > hlen then false
  else
    let rec loop i =
      if i + ilen > hlen then false
      else if String.sub haystack i ilen = ident then
        let left_ok = i = 0 || not (is_ident_char haystack.[i - 1]) in
        let right_ok =
          i + ilen = hlen || not (is_ident_char haystack.[i + ilen])
        in
        if left_ok && right_ok then true else loop (i + 1)
      else loop (i + 1)
    in
    loop 0

let extract_sqlite_unique_columns msg =
  let prefix = "UNIQUE constraint failed:" in
  let plen = String.length prefix in
  let mlen = String.length msg in
  let rec find i =
    if i + plen > mlen then None
    else if String.sub msg i plen = prefix then Some (i + plen)
    else find (i + 1)
  in
  let is_col_list_char = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '.' | ',' | ' ' | '\t' ->
        true
    | _ -> false
  in
  match find 0 with
  | None -> None
  | Some start ->
      let i = ref start in
      while !i < mlen && is_col_list_char msg.[!i] do
        incr i
      done;
      let raw = String.trim (String.sub msg start (!i - start)) in
      let cleaned =
        if String.length raw > 0 && raw.[String.length raw - 1] = '.' then
          String.sub raw 0 (String.length raw - 1)
        else raw
      in
      let cols =
        String.split_on_char ',' cleaned
        |> List.map String.trim
        |> List.filter (fun s -> String.length s > 0)
      in
      if cols = [] then None else Some cols

let matches_unique ?sqlite_columns ~constraint_ ~cause caqti_error =
  let msg = Caqti_error.show caqti_error in
  let uri = Caqti_error.uri caqti_error in
  match Uri.scheme uri |> Option.map String.lowercase_ascii with
  | Some ("postgresql" | "postgres") ->
      cause = Some `Unique_violation
      && contains_exact_identifier msg constraint_
  | Some ("sqlite3" | "sqlite") -> (
      let is_unique_cause =
        match cause with
        | Some `Unique_violation -> true
        | Some #Caqti_error.integrity_constraint_violation ->
            contains_substring msg "UNIQUE constraint failed"
            || contains_substring msg "PRIMARY KEY constraint failed"
        | _ -> false
      in
      if not is_unique_cause then false
      else
        match sqlite_columns with
        | None -> true
        | Some expected_cols -> (
            let norm xs =
              List.map (fun s -> String.lowercase_ascii (String.trim s)) xs
            in
            match extract_sqlite_unique_columns msg with
            | Some actual_cols ->
                List.equal String.equal (norm actual_cols) (norm expected_cols)
            | None -> false))
  | _ -> false

let on_unique ?sqlite_columns ~constraint_ on_conflict f =
  try f ()
  with Error.Db_error { caqti_error; cause; _ } as exn ->
    if matches_unique ?sqlite_columns ~constraint_ ~cause caqti_error then
      Error (on_conflict ())
    else raise exn

let savepoint_on_unique tx ?sqlite_columns ~constraint_ on_conflict f =
  savepoint tx (fun sp_tx ->
      on_unique ?sqlite_columns ~constraint_ on_conflict (fun () -> f sp_tx))

module Internal = struct
  let run_call = run_call
end
