type dialect =
  | Postgres
  | Sqlite

type pool_backend =
  | Wrapped_caqti
  | Owned_eio

type pool_config = {
  uri : Uri.t;
  max_size : int;
  acquire_timeout_s : float;
  rollback_timeout_s : float;
  disconnect_timeout_s : float;
  statement_timeout_ms : int option;
  sqlite_busy_timeout_ms : int;
  application_name : string;
  dev_nested_check : bool;
  backend : pool_backend;
}

let env_positive_int name default =
  match Sys.getenv_opt name with
  | Some raw -> (
      match int_of_string_opt (String.trim raw) with
      | Some n when n > 0 -> n
      | _ -> default)
  | None -> default

let env_nonempty_string name default =
  match Sys.getenv_opt name with
  | Some raw when String.length (String.trim raw) > 0 -> String.trim raw
  | _ -> default

let default_config ?max_size ?(backend = Owned_eio)
    ?(dev_nested_check = true) ?application_name uri =
  let resolved_max_size =
    match max_size with
    | Some n -> n
    | None -> env_positive_int "DB_POOL_MAX_SIZE" 10
  in
  let resolved_app_name =
    match application_name with
    | Some s -> s
    | None -> env_nonempty_string "DB_APPLICATION_NAME" "camavel"
  in
  {
    uri;
    max_size = max 1 resolved_max_size;
    acquire_timeout_s = 5.0;
    rollback_timeout_s = 2.0;
    disconnect_timeout_s = 2.0;
    statement_timeout_ms = None;
    sqlite_busy_timeout_ms = 5000;
    application_name = resolved_app_name;
    dev_nested_check;
    backend;
  }

type pool_stats = {
  dialect : dialect;
  backend : pool_backend;
  max_size : int;
  in_use : int;
  idle : int;
  poisoned_total : int;
  active_txs : int;
}

exception Db_error of {
  caqti_error : Caqti_error.t;
  cause : Caqti_error.cause option;
  query_name : string option;
}
exception Tx_closed of { tx_id : int64; op : string }
exception Tx_concurrent_use of { tx_id : int64; op : string; active_op : string }
exception Nested_pool_checkout of { active_tx_id : int64; attempted_op : string }
exception Pool_acquire_timeout of { max_size : int; timeout_s : float }
exception Pool_draining
exception Uncertain_commit of { tx_id : int64; cause : exn }

let () =
  Printexc.register_printer (function
    | Db_error { caqti_error; query_name; _ } ->
        Some
          (Printf.sprintf "Db.Db_error(query=%s, %s)"
             (Option.value query_name ~default:"<unnamed>")
             (Caqti_error.show caqti_error))
    | Tx_closed { tx_id; op } ->
        Some (Printf.sprintf "Db.Tx_closed(tx=%Ld, op=%s)" tx_id op)
    | Tx_concurrent_use { tx_id; op; active_op } ->
        Some
          (Printf.sprintf "Db.Tx_concurrent_use(tx=%Ld, op=%s, active=%s)"
             tx_id op active_op)
    | Nested_pool_checkout { active_tx_id; attempted_op } ->
        Some
          (Printf.sprintf
             "Db.Nested_pool_checkout(active_tx=%Ld, attempted=%s)"
             active_tx_id attempted_op)
    | Pool_acquire_timeout { max_size; timeout_s } ->
        Some
          (Printf.sprintf "Db.Pool_acquire_timeout(max_size=%d, timeout=%.2fs)"
             max_size timeout_s)
    | Pool_draining -> Some "Db.Pool_draining"
    | Uncertain_commit { tx_id; cause } ->
        Some
          (Printf.sprintf "Db.Uncertain_commit(tx=%Ld, cause=%s)" tx_id
             (Printexc.to_string cause))
    | _ -> None)

let dialect_of_uri uri =
  match Uri.scheme uri with
  | Some ("postgresql" | "postgres") -> Postgres
  | Some ("sqlite3" | "sqlite") -> Sqlite
  | Some other -> invalid_arg ("Unsupported database URI scheme: " ^ other)
  | None -> invalid_arg ("Missing scheme in database URI: " ^ Uri.to_string uri)

let active_tx_key : int64 Eio.Fiber.key = Eio.Fiber.create_key ()
let next_tx_id = Atomic.make 1L

let rec alloc_tx_id () =
  let cur = Atomic.get next_tx_id in
  let nxt = Int64.add cur 1L in
  if Atomic.compare_and_set next_tx_id cur nxt then cur else alloc_tx_id ()

let extract_cause (err : [< Caqti_error.t ]) : Caqti_error.cause option =
  match err with
  | (`Request_failed _ | `Response_failed _) as q -> Some (Caqti_error.cause q)
  | _ -> None

let raise_db_error ?query_name (err : [< Caqti_error.t ]) =
  let cause = extract_cause err in
  raise (Db_error { caqti_error = (err :> Caqti_error.t); cause; query_name })

let contains_substring haystack needle =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 then
    true
  else if nlen > hlen then
    false
  else
    let rec loop i =
      if i + nlen > hlen then
        false
      else if String.sub haystack i nlen = needle then
        true
      else
        loop (i + 1)
    in
    loop 0

module Query_registry = struct
  type dialect_scope = [ `Both | `Postgres_only | `Sqlite_only ]

  type entry =
    | Entry : {
        name : string;
        module_path : string;
        dialects : dialect_scope;
        request : ('a, 'b, 'm) Caqti_request.t;
      } -> entry

  let entries_rev : entry list Atomic.t = Atomic.make []

  let rec register ?(dialects = `Both) ~name ~module_path request =
    let cur = Atomic.get entries_rev in
    let filtered =
      List.filter
        (fun (Entry e) -> not (String.equal e.name name))
        cur
    in
    let updated = Entry { name; module_path; dialects; request } :: filtered in
    if Atomic.compare_and_set entries_rev cur updated then
      request
    else
      register ~dialects ~name ~module_path request

  let all () = List.rev (Atomic.get entries_rev)
  let clear_for_test () = Atomic.set entries_rev []
end

let pg_notify_req =
  Query_registry.register
    ~dialects:`Postgres_only
    ~name:"App.Framework.Db.pg_notify"
    ~module_path:"app/framework/db.ml"
    Caqti_request.Infix.(
      Caqti_type.(t2 string string) ->! Caqti_type.string
      @@ "SELECT pg_notify(?, ?)::text")

let escape_sql_literal s =
  String.split_on_char '\'' s |> String.concat "''"

let exec_oneshot (module C : Caqti_eio.CONNECTION) sql =
  let req =
    Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit) ~oneshot:true sql
  in
  C.exec req ()

let init_connection (config : pool_config) (dialect : dialect)
    (conn : Caqti_eio.connection) : (unit, Caqti_error.call_or_retrieve) result =
  let (module C : Caqti_eio.CONNECTION) = conn in
  match dialect with
  | Postgres -> (
      let app_sql =
        Printf.sprintf "SET application_name = '%s'"
          (escape_sql_literal config.application_name)
      in
      match exec_oneshot (module C) app_sql with
      | Error (#Caqti_error.call_or_retrieve as e) -> Error e
      | Ok () -> (
          match config.statement_timeout_ms with
          | None -> Ok ()
          | Some ms -> (
              match C.set_statement_timeout (Some (float_of_int ms /. 1000.0)) with
              | Ok () -> Ok ()
              | Error (#Caqti_error.call_or_retrieve as e) -> Error e)))
  | Sqlite -> (
      let wal_req =
        Caqti_request.Infix.(Caqti_type.unit ->* Caqti_type.string)
          ~oneshot:true "PRAGMA journal_mode = WAL"
      in
      match C.collect_list wal_req () with
      | Error (#Caqti_error.call_or_retrieve as e) -> Error e
      | Ok _ -> (
          match exec_oneshot (module C) "PRAGMA foreign_keys = ON" with
          | Error (#Caqti_error.call_or_retrieve as e) -> Error e
          | Ok () -> (
              let busy_req =
                Caqti_request.Infix.(Caqti_type.unit ->* Caqti_type.int)
                  ~oneshot:true
                  (Printf.sprintf "PRAGMA busy_timeout = %d"
                     config.sqlite_busy_timeout_ms)
              in
              match C.collect_list busy_req () with
              | Ok _ -> Ok ()
              | Error (#Caqti_error.call_or_retrieve as e) -> Error e)))

module Pool = struct
  type owned_state = {
    slots : Eio.Semaphore.t;
    mu : Eio.Mutex.t;
    drain_cond : Eio.Condition.t;
    mutable idle_conns : Caqti_eio.connection list;
    mutable in_use : int;
    mutable poisoned_total : int;
  }

  type wrapped_state = {
    caqti_pool : (Caqti_eio.connection, Caqti_error.t) Caqti_eio.Pool.t;
    mu : Eio.Mutex.t;
    drain_cond : Eio.Condition.t;
    mutable in_use : int;
    mutable poisoned_total : int;
  }

  type backend_impl =
    | Owned of owned_state
    | Wrapped of wrapped_state

  type t = {
    sw : Eio.Switch.t;
    clock : float Eio.Time.clock_ty Eio.Resource.t;
    stdenv : Caqti_eio.stdenv;
    config : pool_config;
    dialect : dialect;
    draining : bool Atomic.t;
    closed : bool Atomic.t;
    active_txs : int Atomic.t;
    impl : backend_impl;
  }

  let check_nested_guard (pool : t) ~attempted_op =
    match Eio.Fiber.get active_tx_key with
    | None -> ()
    | Some active_tx_id ->
        if pool.config.dev_nested_check then
          raise (Nested_pool_checkout { active_tx_id; attempted_op })

  let effective_uri (config : pool_config) (dialect : dialect) =
    match dialect with
    | Postgres ->
        if Option.is_some (Uri.get_query_param config.uri "application_name") then
          config.uri
        else
          Uri.add_query_param' config.uri
            ("application_name", config.application_name)
    | Sqlite -> config.uri

  let disconnect_bounded_status (pool : t) (conn : Caqti_eio.connection) : bool =
    let (module C : Caqti_eio.CONNECTION) = conn in
    let stuck_in_use = ref false in
    Eio.Cancel.protect (fun () ->
      try
        ignore
          (Eio.Time.with_timeout pool.clock pool.config.disconnect_timeout_s
             (fun () ->
               C.disconnect ();
               Ok ()))
      with
      | Failure _ ->
          (* Upstream caqti-driver-postgresql 3.1.0 leaves [in_use := true] and
             calls [PQresetStart] when cancelled mid-query, causing
             [C.disconnect ()] to raise [Failure] before [db#finish]. Returning
             [true] lets the caller clear its reference and run a major GC cycle
             so [Postgresql]'s finalizer invokes [PQfinish] immediately. *)
          stuck_in_use := true
      | _ -> ());
    !stuck_in_use

  let disconnect_bounded (pool : t) (conn : Caqti_eio.connection) : unit =
    ignore (disconnect_bounded_status pool conn)

  let validate_bounded (pool : t) (conn : Caqti_eio.connection) =
    let (module C : Caqti_eio.CONNECTION) = conn in
    try
      match
        Eio.Time.with_timeout pool.clock pool.config.disconnect_timeout_s
          (fun () -> Ok (C.validate ()))
      with
      | Ok is_ok -> is_ok
      | Error `Timeout -> false
    with
    | Eio.Cancel.Cancelled _ as exn ->
        disconnect_bounded pool conn;
        raise exn
    | _ -> false

  let connect_fresh (pool : t) : Caqti_eio.connection =
    let uri = effective_uri pool.config pool.dialect in
    Eio.Cancel.protect (fun () ->
      let connect_res =
        try
          Eio.Time.with_timeout_exn pool.clock pool.config.acquire_timeout_s
            (fun () ->
              Caqti_eio_unix.connect ~sw:pool.sw ~stdenv:pool.stdenv uri)
        with Eio.Time.Timeout ->
          raise
            (Pool_acquire_timeout
               {
                 max_size = pool.config.max_size;
                 timeout_s = pool.config.acquire_timeout_s;
               })
      in
      match connect_res with
      | Error err -> raise_db_error ~query_name:"Pool.connect" err
      | Ok conn -> (
          try
            match init_connection pool.config pool.dialect conn with
            | Ok () -> conn
            | Error err ->
                disconnect_bounded pool conn;
                raise_db_error ~query_name:"Pool.init_connection" err
          with exn ->
            disconnect_bounded pool conn;
            raise exn))

  let release_owned_handle (pool : t) (st : owned_state)
      (handle_ref : Caqti_eio.connection option ref) ~(poisoned : bool) : bool =
    match !handle_ref with
    | None -> false
    | Some conn ->
        handle_ref := None;
        let to_disconnect = ref false in
        let drop =
          poisoned || Atomic.get pool.draining || Atomic.get pool.closed
        in
        if drop then
          to_disconnect := true
        else
          Eio.Mutex.use_rw ~protect:true st.mu (fun () ->
            if Atomic.get pool.draining || Atomic.get pool.closed then
              to_disconnect := true
            else
              st.idle_conns <- conn :: st.idle_conns);
        if !to_disconnect then
          disconnect_bounded_status pool conn
        else
          false

  let with_owned_slot (pool : t) (st : owned_state)
      (f : Caqti_eio.connection -> bool ref -> 'a) : 'a =
    if Atomic.get pool.draining || Atomic.get pool.closed then
      raise Pool_draining;
    (try
       Eio.Time.with_timeout_exn pool.clock pool.config.acquire_timeout_s
         (fun () -> Eio.Semaphore.acquire st.slots)
     with Eio.Time.Timeout ->
       raise
         (Pool_acquire_timeout
            {
              max_size = pool.config.max_size;
              timeout_s = pool.config.acquire_timeout_s;
            }));
    let acquired_in_use = ref false in
    let handle_ref : Caqti_eio.connection option ref = ref None in
    let poisoned = ref false in
    Fun.protect
      (fun () ->
        if Atomic.get pool.draining || Atomic.get pool.closed then
          raise Pool_draining;
        let popped =
          Eio.Cancel.protect (fun () ->
            Eio.Mutex.use_rw ~protect:true st.mu (fun () ->
              st.in_use <- st.in_use + 1;
              acquired_in_use := true;
              match st.idle_conns with
              | hd :: tl ->
                  st.idle_conns <- tl;
                  Some hd
              | [] -> None))
        in
        let conn =
          match popped with
          | Some candidate ->
              if validate_bounded pool candidate then
                candidate
              else (
                if disconnect_bounded_status pool candidate then Gc.full_major ();
                connect_fresh pool)
          | None -> connect_fresh pool
        in
        handle_ref := Some conn;
        Eio.Fiber.check ();
        f conn poisoned)
      ~finally:(fun () ->
        Eio.Cancel.protect (fun () ->
          let needs_gc_reap =
            release_owned_handle pool st handle_ref ~poisoned:!poisoned
          in
          if needs_gc_reap then Gc.full_major ();
          if !acquired_in_use then
            Eio.Mutex.use_rw ~protect:true st.mu (fun () ->
              if !poisoned then
                st.poisoned_total <- st.poisoned_total + 1;
              st.in_use <- max 0 (st.in_use - 1);
              if st.in_use = 0 then
                Eio.Condition.broadcast st.drain_cond);
          Eio.Semaphore.release st.slots))

  type 'a wrapped_outcome =
    | Wrapped_val of 'a
    | Wrapped_exn of exn

  let with_wrapped_slot (pool : t) (st : wrapped_state)
      (f : Caqti_eio.connection -> bool ref -> 'a) : 'a =
    if Atomic.get pool.draining || Atomic.get pool.closed then
      raise Pool_draining;
    let poisoned = ref false in
    let needs_gc_reap = ref false in
    let entered = ref false in
    let mark_enter () =
      if not !entered then (
        entered := true;
        Eio.Cancel.protect (fun () ->
          Eio.Mutex.use_rw ~protect:true st.mu (fun () ->
            st.in_use <- st.in_use + 1)))
    in
    let mark_exit () =
      if !entered then (
        entered := false;
        Eio.Cancel.protect (fun () ->
          Eio.Mutex.use_rw ~protect:true st.mu (fun () ->
            if !poisoned then
              st.poisoned_total <- st.poisoned_total + 1;
            st.in_use <- max 0 (st.in_use - 1);
            if st.in_use = 0 then
              Eio.Condition.broadcast st.drain_cond)))
    in
    let outcome_ref : 'a wrapped_outcome option ref = ref None in
    let pool_res =
      Fun.protect ~finally:mark_exit (fun () ->
        try
          Eio.Time.with_timeout_exn pool.clock pool.config.acquire_timeout_s
            (fun () ->
              Caqti_eio.Pool.use
                (fun conn ->
                  mark_enter ();
                  (try
                     let v = f conn poisoned in
                     outcome_ref := Some (Wrapped_val v)
                   with exn ->
                     outcome_ref := Some (Wrapped_exn exn));
                  if !poisoned || Atomic.get pool.draining || Atomic.get pool.closed
                  then
                    if disconnect_bounded_status pool conn then
                      needs_gc_reap := true;
                  Ok ())
                st.caqti_pool)
        with Eio.Time.Timeout ->
          if not !entered then
            raise
              (Pool_acquire_timeout
                 {
                   max_size = pool.config.max_size;
                   timeout_s = pool.config.acquire_timeout_s;
                 })
          else
            raise Eio.Time.Timeout)
    in
    if !needs_gc_reap then Gc.full_major ();
    match !outcome_ref, pool_res with
    | Some (Wrapped_val v), _ -> v
    | Some (Wrapped_exn exn), _ -> raise exn
    | None, Error err -> raise_db_error ~query_name:"Wrapped_caqti.use" err
    | None, Ok () -> assert false

  let with_slot (pool : t) (f : Caqti_eio.connection -> bool ref -> 'a) : 'a =
    match pool.impl with
    | Owned st -> with_owned_slot pool st f
    | Wrapped st -> with_wrapped_slot pool st f

  let dialect pool = pool.dialect

  let stats pool =
    let active_txs = Atomic.get pool.active_txs in
    match pool.impl with
    | Owned st ->
        Eio.Cancel.protect (fun () ->
          Eio.Mutex.use_ro st.mu (fun () ->
            {
              dialect = pool.dialect;
              backend = pool.config.backend;
              max_size = pool.config.max_size;
              in_use = st.in_use;
              idle = List.length st.idle_conns;
              poisoned_total = st.poisoned_total;
              active_txs;
            }))
    | Wrapped st ->
        Eio.Cancel.protect (fun () ->
          Eio.Mutex.use_ro st.mu (fun () ->
            let total_open = Caqti_eio.Pool.size st.caqti_pool in
            {
              dialect = pool.dialect;
              backend = pool.config.backend;
              max_size = pool.config.max_size;
              in_use = st.in_use;
              idle = max 0 (total_open - st.in_use);
              poisoned_total = st.poisoned_total;
              active_txs;
            }))

  let drain_owned (pool : t) (st : owned_state) ~timeout_s =
    Atomic.set pool.draining true;
    let pop_all_idle () =
      Eio.Cancel.protect (fun () ->
        Eio.Mutex.use_rw ~protect:true st.mu (fun () ->
          let cur = st.idle_conns in
          st.idle_conns <- [];
          cur))
    in
    List.iter (disconnect_bounded pool) (pop_all_idle ());
    (try
       ignore
         (Eio.Time.with_timeout pool.clock timeout_s (fun () ->
            let rec wait_loop () =
              let busy =
                Eio.Mutex.use_ro st.mu (fun () -> st.in_use > 0)
              in
              if busy then (
                Eio.Condition.await_no_mutex st.drain_cond;
                wait_loop ())
              else
                Ok ()
            in
            wait_loop ()))
     with _ -> ());
    List.iter (disconnect_bounded pool) (pop_all_idle ())

  let drain_wrapped (pool : t) (st : wrapped_state) ~timeout_s =
    Atomic.set pool.draining true;
    let deadline = Eio.Time.now pool.clock +. timeout_s in
    (try
       let wait_budget = max 0.01 (deadline -. Eio.Time.now pool.clock) in
       ignore
         (Eio.Time.with_timeout pool.clock wait_budget (fun () ->
            let rec wait_loop () =
              let busy =
                Eio.Mutex.use_ro st.mu (fun () -> st.in_use > 0)
              in
              if busy then (
                Eio.Condition.await_no_mutex st.drain_cond;
                wait_loop ())
              else
                Ok ()
            in
            wait_loop ()))
     with _ -> ());
    Eio.Cancel.protect (fun () ->
      let rem = max 0.05 (deadline -. Eio.Time.now pool.clock) in
      try
        ignore
          (Eio.Time.with_timeout pool.clock rem (fun () ->
             Caqti_eio.Pool.drain st.caqti_pool;
             Ok ()))
      with _ -> ())

  let drain pool ~timeout_s =
    match pool.impl with
    | Owned st -> drain_owned pool st ~timeout_s
    | Wrapped st -> drain_wrapped pool st ~timeout_s

  let close pool =
    if Atomic.compare_and_set pool.closed false true then
      if not (Atomic.get pool.draining) then
        drain pool ~timeout_s:pool.config.disconnect_timeout_s

  let with_pool ~sw ~clock ~stdenv ~(config : pool_config) f =
    let dialect = dialect_of_uri config.uri in
    let clock_res = (clock :> float Eio.Time.clock_ty Eio.Resource.t) in
    let caqti_env = (stdenv :> Caqti_eio.stdenv) in
    let conn_uri = effective_uri config dialect in
    let impl =
      match config.backend with
      | Owned_eio ->
          Owned
            {
              slots = Eio.Semaphore.make config.max_size;
              mu = Eio.Mutex.create ();
              drain_cond = Eio.Condition.create ();
              idle_conns = [];
              in_use = 0;
              poisoned_total = 0;
            }
      | Wrapped_caqti ->
          let pool_cfg =
            Caqti.Pool.Config.create
              ~max_size:config.max_size
              ~max_idle_size:config.max_size
              ()
          in
          let post_connect conn =
            match init_connection config dialect conn with
            | Ok () -> Ok ()
            | Error e -> Error (`Post_connect e)
          in
          let caqti_pool =
            match
              Caqti_eio_unix.connect_pool
                ~sw
                ~stdenv:caqti_env
                ~pool_config:pool_cfg
                ~post_connect
                conn_uri
            with
            | Ok p -> p
            | Error err -> raise_db_error ~query_name:"Wrapped_caqti.connect_pool" err
          in
          Wrapped
            {
              caqti_pool;
              mu = Eio.Mutex.create ();
              drain_cond = Eio.Condition.create ();
              in_use = 0;
              poisoned_total = 0;
            }
    in
    let pool =
      {
        sw;
        clock = clock_res;
        stdenv = caqti_env;
        config;
        dialect;
        draining = Atomic.make false;
        closed = Atomic.make false;
        active_txs = Atomic.make 0;
        impl;
      }
    in
    Eio.Switch.on_release sw (fun () -> close pool);
    Fun.protect ~finally:(fun () -> close pool) (fun () -> f pool)

  let with_connection pool f =
    check_nested_guard pool ~attempted_op:"Db.Pool.with_connection";
    with_slot pool (fun conn _poisoned -> f conn)
end

module Tx = struct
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
  }

  let dialect tx = tx.pool.dialect
  let id tx = tx.id
end

let enter_tx_op (tx : Tx.t) ~op =
  match tx.state with
  | Tx.Closed | Tx.Poisoned _ ->
      raise (Tx_closed { tx_id = tx.id; op })
  | Tx.In_flight { op = active_op } ->
      raise (Tx_concurrent_use { tx_id = tx.id; op; active_op })
  | Tx.Committing ->
      raise (Tx_concurrent_use { tx_id = tx.id; op; active_op = "COMMIT" })
  | Tx.Rolling_back ->
      raise (Tx_concurrent_use { tx_id = tx.id; op; active_op = "ROLLBACK" })
  | Tx.Open_idle ->
      tx.state <- Tx.In_flight { op }

let run_tx_call (tx : Tx.t) ~op ?name
    (call : (module Caqti_eio.CONNECTION) -> ('a, [< Caqti_error.t ]) result) : 'a =
  enter_tx_op tx ~op;
  let (module C : Caqti_eio.CONNECTION) = tx.conn in
  match call (module C) with
  | Ok v ->
      tx.state <- Tx.Open_idle;
      v
  | Error err ->
      tx.state <- Tx.Open_idle;
      raise_db_error ?query_name:name err
  | exception (Eio.Cancel.Cancelled _ as exn) ->
      tx.state <- Tx.Poisoned "cancelled_in_flight";
      tx.poison_slot := true;
      raise exn
  | exception exn ->
      tx.state <- Tx.Poisoned "unexpected_exception_in_flight";
      tx.poison_slot := true;
      raise exn

let rollback_tx_protected (tx : Tx.t) =
  let (module C : Caqti_eio.CONNECTION) = tx.conn in
  Eio.Cancel.protect (fun () ->
    match tx.state with
    | Tx.Closed -> ()
    | Tx.Poisoned _ ->
        tx.poison_slot := true
    | Tx.In_flight _ | Tx.Committing | Tx.Rolling_back ->
        tx.state <- Tx.Poisoned "desynced_on_rollback";
        tx.poison_slot := true
    | Tx.Open_idle -> (
        tx.state <- Tx.Rolling_back;
        let rb_res =
          try
            Eio.Time.with_timeout tx.pool.clock tx.pool.config.rollback_timeout_s
              (fun () -> Ok (exec_oneshot (module C) "ROLLBACK"))
          with _ -> Error `Timeout
        in
        match rb_res with
        | Ok (Ok ()) ->
            tx.state <- Tx.Closed
        | Ok (Error _) | Error `Timeout ->
            tx.state <- Tx.Poisoned "rollback_failed_or_timed_out";
            tx.poison_slot := true))

let begin_sql (dialect : dialect) ~isolation ~sqlite_mode =
  match dialect with
  | Postgres -> (
      match isolation with
      | None | Some `Read_committed -> "BEGIN"
      | Some `Repeatable_read -> "BEGIN ISOLATION LEVEL REPEATABLE READ"
      | Some `Serializable -> "BEGIN ISOLATION LEVEL SERIALIZABLE")
  | Sqlite -> (
      match sqlite_mode with
      | Some `Immediate -> "BEGIN IMMEDIATE"
      | None | Some `Deferred -> (
          match isolation with
          | Some `Serializable -> "BEGIN IMMEDIATE"
          | _ -> "BEGIN"))

let transaction ?isolation ?sqlite_mode (pool : Pool.t)
    (callback : Tx.t -> ('a, 'e) result) : ('a, 'e) result =
  Pool.check_nested_guard pool ~attempted_op:"Db.transaction";
  Pool.with_slot pool (fun conn poison_slot ->
    let (module C : Caqti_eio.CONNECTION) = conn in
    let tx_id = alloc_tx_id () in
    let start_sql = begin_sql pool.dialect ~isolation ~sqlite_mode in
    (match exec_oneshot (module C) start_sql with
     | Ok () -> ()
     | Error err ->
         poison_slot := true;
         raise_db_error ~query_name:"BEGIN" err
     | exception exn ->
         poison_slot := true;
         raise exn);
    Atomic.incr pool.active_txs;
    let tx =
      {
        Tx.id = tx_id;
        pool;
        conn;
        poison_slot;
        state = Tx.Open_idle;
        next_savepoint = 0;
      }
    in
    Fun.protect
      ~finally:(fun () ->
        Atomic.decr pool.active_txs;
        match tx.state with
        | Tx.Closed -> ()
        | Tx.Poisoned _ -> poison_slot := true
        | _ -> rollback_tx_protected tx)
      (fun () ->
        let cb_res =
          try Eio.Fiber.with_binding active_tx_key tx_id (fun () -> callback tx)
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
            | Tx.Open_idle -> (
                tx.state <- Tx.Committing;
                match exec_oneshot (module C) "COMMIT" with
                | Ok () ->
                    tx.state <- Tx.Closed;
                    Ok v
                | Error err ->
                    tx.state <- Tx.Poisoned "commit_error";
                    poison_slot := true;
                    raise
                      (Uncertain_commit
                         {
                           tx_id;
                           cause =
                             Db_error
                               {
                                 caqti_error = (err :> Caqti_error.t);
                                 cause = extract_cause err;
                                 query_name = Some "COMMIT";
                               };
                         })
                | exception exn ->
                    tx.state <- Tx.Poisoned "commit_cancelled";
                    poison_slot := true;
                    raise (Uncertain_commit { tx_id; cause = exn }))
            | Tx.Closed | Tx.Poisoned _ ->
                poison_slot := true;
                raise (Tx_closed { tx_id; op = "COMMIT" })
            | Tx.In_flight { op = active_op } ->
                poison_slot := true;
                raise (Tx_concurrent_use { tx_id; op = "COMMIT"; active_op })
            | Tx.Committing | Tx.Rolling_back ->
                poison_slot := true;
                raise (Tx_closed { tx_id; op = "COMMIT" }))))

let savepoint (tx : Tx.t) (f : Tx.t -> ('a, 'e) result) : ('a, 'e) result =
  tx.next_savepoint <- tx.next_savepoint + 1;
  let sp = Printf.sprintf "sp_%d" tx.next_savepoint in
  run_tx_call tx ~op:("SAVEPOINT " ^ sp) ~name:"SAVEPOINT" (fun (module C) ->
    exec_oneshot (module C) ("SAVEPOINT " ^ sp));
  let rollback_sp () =
    Eio.Cancel.protect (fun () ->
      match tx.state with
      | Tx.Open_idle -> (
          tx.state <- Tx.Rolling_back;
          let (module C : Caqti_eio.CONNECTION) = tx.conn in
          let ok =
            try
              match
                Eio.Time.with_timeout tx.pool.clock tx.pool.config.rollback_timeout_s
                  (fun () ->
                    match exec_oneshot (module C) ("ROLLBACK TO SAVEPOINT " ^ sp) with
                    | Error _ as e -> e
                    | Ok () -> exec_oneshot (module C) ("RELEASE SAVEPOINT " ^ sp))
              with
              | Ok () -> true
              | _ -> false
            with _ -> false
          in
          if ok then
            tx.state <- Tx.Open_idle
          else (
            tx.state <- Tx.Poisoned "savepoint_rollback_failed";
            tx.poison_slot := true))
      | _ ->
          tx.state <- Tx.Poisoned "savepoint_desynced";
          tx.poison_slot := true)
  in
  match f tx with
  | Ok v ->
      run_tx_call tx ~op:("RELEASE SAVEPOINT " ^ sp) ~name:"RELEASE SAVEPOINT"
        (fun (module C) -> exec_oneshot (module C) ("RELEASE SAVEPOINT " ^ sp));
      Ok v
  | Error _ as err ->
      rollback_sp ();
      err
  | exception exn ->
      rollback_sp ();
      raise exn

let on_unique ?sqlite_columns ~constraint_ on_conflict f =
  try f ()
  with Db_error { caqti_error; cause; _ } as exn ->
    let msg = Caqti_error.show caqti_error in
    let uri = Caqti_error.uri caqti_error in
    let matched =
      match Uri.scheme uri with
      | Some ("postgresql" | "postgres") ->
          cause = Some `Unique_violation && contains_substring msg constraint_
      | Some ("sqlite3" | "sqlite") ->
          let is_unique_cause =
            match cause with
            | Some `Unique_violation -> true
            | Some (#Caqti_error.integrity_constraint_violation) ->
                contains_substring msg "UNIQUE constraint failed"
                || contains_substring msg "PRIMARY KEY constraint failed"
            | _ -> false
          in
          if not is_unique_cause then
            false
          else (
            match sqlite_columns with
            | None -> true
            | Some cols -> List.for_all (contains_substring msg) cols)
      | _ -> false
    in
    if matched then Error (on_conflict ()) else raise exn

let exec ?name tx req param =
  let op = Option.value name ~default:"Db.exec" in
  run_tx_call tx ~op ?name (fun (module C) -> C.exec req param)

let find ?name tx req param =
  let op = Option.value name ~default:"Db.find" in
  run_tx_call tx ~op ?name (fun (module C) -> C.find req param)

let find_opt ?name tx req param =
  let op = Option.value name ~default:"Db.find_opt" in
  run_tx_call tx ~op ?name (fun (module C) -> C.find_opt req param)

let collect_list ?name tx req param =
  let op = Option.value name ~default:"Db.collect_list" in
  run_tx_call tx ~op ?name (fun (module C) -> C.collect_list req param)

let notify tx ~channel ~payload =
  match Tx.dialect tx with
  | Postgres ->
      ignore
        (find ~name:"App.Framework.Db.pg_notify" tx pg_notify_req
           (channel, payload))
  | Sqlite -> ()

let run_pool_single ?name (pool : Pool.t) ~attempted_op
    (call : (module Caqti_eio.CONNECTION) -> ('a, [< Caqti_error.t ]) result) : 'a =
  Pool.check_nested_guard pool ~attempted_op;
  Pool.with_slot pool (fun conn poison_slot ->
    let (module C : Caqti_eio.CONNECTION) = conn in
    match call (module C) with
    | Ok v -> v
    | Error err -> raise_db_error ?query_name:name err
    | exception exn ->
        poison_slot := true;
        raise exn)

let query_find_opt ?name pool req param =
  run_pool_single ?name pool ~attempted_op:"Db.query_find_opt" (fun (module C) ->
    C.find_opt req param)

let query_collect_list ?name pool req param =
  run_pool_single ?name pool ~attempted_op:"Db.query_collect_list" (fun (module C) ->
    C.collect_list req param)

let query_exec ?name pool req param =
  run_pool_single ?name pool ~attempted_op:"Db.query_exec" (fun (module C) ->
    C.exec req param)
