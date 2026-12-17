type config = {
  uri : Uri.t;
  max_size : int;
  acquire_timeout_s : float;
  rollback_timeout_s : float;
  disconnect_timeout_s : float;
  statement_timeout_ms : int option;
  sqlite_busy_timeout_ms : int;
  application_name : string;
  dev_nested_check : bool;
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

let default_config ?max_size ?(acquire_timeout_s = 5.0)
    ?(rollback_timeout_s = 2.0) ?(disconnect_timeout_s = 2.0)
    ?statement_timeout_ms ?(sqlite_busy_timeout_ms = 5000)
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
    acquire_timeout_s;
    rollback_timeout_s;
    disconnect_timeout_s;
    statement_timeout_ms;
    sqlite_busy_timeout_ms;
    application_name = resolved_app_name;
    dev_nested_check;
  }

type stats = {
  dialect : Dialect.t;
  max_size : int;
  in_use : int;
  idle : int;
  poisoned_total : int;
  active_txs : int;
}

type owned_state = {
  sw : Eio.Switch.t;
  clock : float Eio.Time.clock_ty Eio.Resource.t;
  stdenv : Caqti_eio.stdenv;
  slots : Eio.Semaphore.t;
  mu : Eio.Mutex.t;
  drain_cond : Eio.Condition.t;
  mutable idle_conns : Caqti_eio.connection list;
  mutable in_use : int;
  mutable poisoned_total : int;
}

type impl = Live of owned_state | Mock

type t = {
  config : config;
  dialect : Dialect.t;
  draining : bool Atomic.t;
  closed : bool Atomic.t;
  active_txs : int Atomic.t;
  impl : impl;
}

let active_tx_key : int64 Eio.Fiber.key = Eio.Fiber.create_key ()
let escape_sql_literal s = String.split_on_char '\'' s |> String.concat "''"
let sqlite_minimum_version = "3.35.0"
let sqlite_minimum_version_number = 3_035_000

let format_sqlite_version version_number =
  Printf.sprintf "%d.%d.%d"
    (version_number / 1_000_000)
    (version_number / 1_000 mod 1_000)
    (version_number mod 1_000)

let sqlite_version () = format_sqlite_version (Sqlite3.sqlite_version ())

let sqlite_version_supported () =
  Sqlite3.sqlite_version () >= sqlite_minimum_version_number

let check_sqlite_version version_number =
  if version_number < sqlite_minimum_version_number then
    raise
      (Error.Sqlite_version_too_old
         {
           current = format_sqlite_version version_number;
           minimum = sqlite_minimum_version;
         })

let exec_oneshot_conn (conn : Caqti_eio.connection) sql =
  let (module C : Caqti_eio.CONNECTION) = conn in
  let req =
    Caqti_request.Infix.(Caqti_type.unit ->. Caqti_type.unit) ~oneshot:true sql
  in
  C.exec req ()

let init_connection (config : config) (dialect : Dialect.t)
    (conn : Caqti_eio.connection) : (unit, Caqti_error.call_or_retrieve) result
    =
  let (module C : Caqti_eio.CONNECTION) = conn in
  match dialect with
  | Dialect.Postgres -> (
      let app_sql =
        Printf.sprintf "SET application_name = '%s'"
          (escape_sql_literal config.application_name)
      in
      match exec_oneshot_conn conn app_sql with
      | Error (#Caqti_error.call_or_retrieve as e) -> Error e
      | Ok () -> (
          match exec_oneshot_conn conn "SET TIME ZONE 'UTC'" with
          | Error (#Caqti_error.call_or_retrieve as e) -> Error e
          | Ok () -> (
              match config.statement_timeout_ms with
              | None -> Ok ()
              | Some ms -> (
                  match
                    C.set_statement_timeout (Some (float_of_int ms /. 1000.0))
                  with
                  | Ok () -> Ok ()
                  | Error (#Caqti_error.call_or_retrieve as e) -> Error e))))
  | Dialect.Sqlite -> (
      let busy_req =
        Caqti_request.Infix.(Caqti_type.unit ->* Caqti_type.int)
          ~oneshot:true
          (Printf.sprintf "PRAGMA busy_timeout = %d"
             config.sqlite_busy_timeout_ms)
      in
      match C.collect_list busy_req () with
      | Error (#Caqti_error.call_or_retrieve as e) -> Error e
      | Ok _ -> (
          let wal_req =
            Caqti_request.Infix.(Caqti_type.unit ->* Caqti_type.string)
              ~oneshot:true "PRAGMA journal_mode = WAL"
          in
          match C.collect_list wal_req () with
          | Error (#Caqti_error.call_or_retrieve as e) -> Error e
          | Ok _ -> (
              match exec_oneshot_conn conn "PRAGMA synchronous = NORMAL" with
              | Error (#Caqti_error.call_or_retrieve as e) -> Error e
              | Ok () -> (
                  match exec_oneshot_conn conn "PRAGMA foreign_keys = ON" with
                  | Ok () -> Ok ()
                  | Error (#Caqti_error.call_or_retrieve as e) -> Error e))))

let check_nested_guard (pool : t) ~attempted_op =
  let cur =
    try Eio.Fiber.get active_tx_key with Stdlib.Effect.Unhandled _ -> None
  in
  match cur with
  | None -> ()
  | Some active_tx_id ->
      if pool.config.dev_nested_check then
        raise (Error.Nested_pool_checkout { active_tx_id; attempted_op })

let effective_uri (config : config) (dialect : Dialect.t) =
  match dialect with
  | Dialect.Postgres ->
      if Option.is_some (Uri.get_query_param config.uri "application_name") then
        config.uri
      else
        Uri.add_query_param' config.uri
          ("application_name", config.application_name)
  | Dialect.Sqlite -> config.uri

let disconnect_bounded_status (st : owned_state) (config : config)
    (conn : Caqti_eio.connection) : bool =
  let (module C : Caqti_eio.CONNECTION) = conn in
  let stuck_in_use = ref false in
  Eio.Cancel.protect (fun () ->
      try
        ignore
          (Eio.Time.with_timeout st.clock config.disconnect_timeout_s (fun () ->
               C.disconnect ();
               Ok ()))
      with
      | Failure _ ->
          (* Upstream caqti-driver-postgresql leaves in_use set when cancelled
             mid-query, so disconnect raises Failure before db#finish. Returning
             true signals the caller to drop references and run a major GC
             cycle so Postgresql's finalizer closes the backend socket. *)
          stuck_in_use := true
      | _ -> ());
  !stuck_in_use

let disconnect_bounded st config conn =
  ignore (disconnect_bounded_status st config conn)

let validate_bounded ?timeout_s (st : owned_state) (config : config)
    (conn : Caqti_eio.connection) =
  let (module C : Caqti_eio.CONNECTION) = conn in
  let eff_timeout =
    Option.value timeout_s ~default:config.disconnect_timeout_s
  in
  try
    match
      Eio.Time.with_timeout st.clock eff_timeout (fun () -> Ok (C.validate ()))
    with
    | Ok is_ok -> is_ok
    | Error `Timeout -> false
  with
  | Eio.Cancel.Cancelled _ as exn ->
      disconnect_bounded st config conn;
      raise exn
  | _ -> false

let connect_fresh ?acquire_timeout_s (pool : t) (st : owned_state) :
    Caqti_eio.connection =
  let uri = effective_uri pool.config pool.dialect in
  let eff_timeout =
    Option.value acquire_timeout_s ~default:pool.config.acquire_timeout_s
  in
  Eio.Cancel.protect (fun () ->
      let connect_res =
        try
          Eio.Time.with_timeout_exn st.clock eff_timeout (fun () ->
              Caqti_eio_unix.connect ~sw:st.sw ~stdenv:st.stdenv uri)
        with Eio.Time.Timeout ->
          raise
            (Error.Pool_acquire_timeout
               { max_size = pool.config.max_size; timeout_s = eff_timeout })
      in
      match connect_res with
      | Error err -> Error.raise_caqti ~query_name:"Pool.connect" err
      | Ok conn -> (
          try
            match init_connection pool.config pool.dialect conn with
            | Ok () -> conn
            | Error err ->
                disconnect_bounded st pool.config conn;
                Error.raise_caqti ~query_name:"Pool.init_connection" err
          with exn ->
            disconnect_bounded st pool.config conn;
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
      if drop then to_disconnect := true
      else
        Eio.Mutex.use_rw ~protect:true st.mu (fun () ->
            if Atomic.get pool.draining || Atomic.get pool.closed then
              to_disconnect := true
            else st.idle_conns <- conn :: st.idle_conns);
      if !to_disconnect then disconnect_bounded_status st pool.config conn
      else false

let with_owned_slot ?acquire_timeout_s (pool : t) (st : owned_state)
    (f : Caqti_eio.connection -> bool ref -> 'a) : 'a =
  if Atomic.get pool.draining || Atomic.get pool.closed then
    raise Error.Pool_draining;
  let eff_timeout =
    Option.value acquire_timeout_s ~default:pool.config.acquire_timeout_s
  in
  let acquired_slot = ref false in
  let acquired_in_use = ref false in
  let handle_ref : Caqti_eio.connection option ref = ref None in
  let poisoned = ref false in
  Fun.protect
    (fun () ->
      (try
         Eio.Time.with_timeout_exn st.clock eff_timeout (fun () ->
             Eio.Semaphore.acquire st.slots;
             acquired_slot := true)
       with Eio.Time.Timeout ->
         raise
           (Error.Pool_acquire_timeout
              { max_size = pool.config.max_size; timeout_s = eff_timeout }));
      if Atomic.get pool.draining || Atomic.get pool.closed then
        raise Error.Pool_draining;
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
            let val_timeout =
              Float.min eff_timeout pool.config.disconnect_timeout_s
            in
            if validate_bounded ~timeout_s:val_timeout st pool.config candidate
            then candidate
            else (
              if disconnect_bounded_status st pool.config candidate then
                Gc.full_major ();
              connect_fresh ~acquire_timeout_s:eff_timeout pool st)
        | None -> connect_fresh ~acquire_timeout_s:eff_timeout pool st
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
                if !poisoned then st.poisoned_total <- st.poisoned_total + 1;
                st.in_use <- max 0 (st.in_use - 1);
                if st.in_use = 0 then Eio.Condition.broadcast st.drain_cond);
          if !acquired_slot then Eio.Semaphore.release st.slots))

let with_slot (pool : t) f =
  match pool.impl with
  | Live st -> with_owned_slot pool st f
  | Mock ->
      invalid_arg "Camavel_db.Pool: cannot execute queries against a mock pool"

let with_timeout_slot ~timeout_s (pool : t)
    (f : Caqti_eio.connection -> bool ref -> 'a) : ('a, string) result =
  if (not (Float.is_finite timeout_s)) || timeout_s <= 0.0 then
    Error "invalid_timeout"
  else if Atomic.get pool.draining || Atomic.get pool.closed then
    Error "pool_draining"
  else
    match pool.impl with
    | Mock -> Error "mock_pool"
    | Live st -> (
        try
          match
            Eio.Time.with_timeout st.clock timeout_s (fun () ->
                with_owned_slot
                  ~acquire_timeout_s:
                    (Float.min timeout_s pool.config.acquire_timeout_s) pool st
                  (fun conn poisoned ->
                    try Ok (Ok (f conn poisoned)) with
                    | Eio.Cancel.Cancelled _ as exn ->
                        poisoned := true;
                        raise exn
                    | exn ->
                        poisoned := true;
                        Ok (Error (Printexc.to_string exn))))
          with
          | Ok (Ok v) -> Ok v
          | Ok (Error msg) -> Error msg
          | Error `Timeout -> Error "timeout"
        with
        | Eio.Cancel.Cancelled _ as exn -> raise exn
        | Error.Pool_draining -> Error "pool_draining"
        | Error.Pool_acquire_timeout _ -> Error "timeout"
        | Error.Db_error { caqti_error; _ } ->
            Error (Caqti_error.show caqti_error)
        | exn -> Error (Printexc.to_string exn))

let ping_req =
  Query_registry.register ~dialects:`Both ~name:"Camavel_db.Pool.ping"
    ~module_path:"packages/camavel_db/pool.ml"
    Caqti_request.Infix.((Caqti_type.unit ->! Caqti_type.int) @@ "SELECT 1")

let ensure_registered () = ignore ping_req

let ping ?(timeout_s = 1.0) pool =
  if (not (Float.is_finite timeout_s)) || timeout_s <= 0.0 then
    Error "invalid_timeout"
  else if Atomic.get pool.draining || Atomic.get pool.closed then
    Error "pool_draining"
  else
    match pool.impl with
    | Mock -> Error "mock_pool"
    | Live st -> (
        let t0 = Eio.Time.now st.clock in
        match
          with_timeout_slot ~timeout_s pool (fun conn poisoned ->
              let (module C : Caqti_eio.CONNECTION) = conn in
              match C.find ping_req () with
              | Ok 1 ->
                  let ms =
                    Float.max 0.0 ((Eio.Time.now st.clock -. t0) *. 1000.0)
                  in
                  Ok ms
              | Ok other ->
                  poisoned := true;
                  Error (Printf.sprintf "unexpected ping result: %d" other)
              | Error err ->
                  poisoned := true;
                  Error (Caqti_error.show err))
        with
        | Ok (Ok ms) -> Ok ms
        | Ok (Error msg) -> Error msg
        | Error msg -> Error msg)

let make_mock ~dialect ?(max_size = 4) () =
  let uri =
    match dialect with
    | Dialect.Postgres -> Uri.of_string "postgresql://mock@127.0.0.1:5432/mock"
    | Dialect.Sqlite -> Uri.of_string "sqlite3::memory:"
  in
  {
    config = default_config ~max_size uri;
    dialect;
    draining = Atomic.make false;
    closed = Atomic.make false;
    active_txs = Atomic.make 0;
    impl = Mock;
  }

let dialect pool = pool.dialect
let max_size pool = pool.config.max_size
let is_draining pool = Atomic.get pool.draining

let stats pool =
  let active_txs = Atomic.get pool.active_txs in
  match pool.impl with
  | Mock ->
      {
        dialect = pool.dialect;
        max_size = pool.config.max_size;
        in_use = 0;
        idle = 0;
        poisoned_total = 0;
        active_txs;
      }
  | Live st ->
      Eio.Cancel.protect (fun () ->
          Eio.Mutex.use_ro st.mu (fun () ->
              {
                dialect = pool.dialect;
                max_size = pool.config.max_size;
                in_use = st.in_use;
                idle = List.length st.idle_conns;
                poisoned_total = st.poisoned_total;
                active_txs;
              }))

let drain pool ~timeout_s =
  Atomic.set pool.draining true;
  match pool.impl with
  | Mock -> ()
  | Live st ->
      let pop_all_idle () =
        Eio.Cancel.protect (fun () ->
            Eio.Mutex.use_rw ~protect:true st.mu (fun () ->
                let cur = st.idle_conns in
                st.idle_conns <- [];
                cur))
      in
      List.iter (disconnect_bounded st pool.config) (pop_all_idle ());
      (try
         ignore
           (Eio.Time.with_timeout st.clock timeout_s (fun () ->
                Eio.Mutex.use_ro st.mu (fun () ->
                    while st.in_use > 0 do
                      Eio.Condition.await st.drain_cond st.mu
                    done);
                Ok ()))
       with
      | Eio.Cancel.Cancelled _ as exn -> raise exn
      | _ -> ());
      List.iter (disconnect_bounded st pool.config) (pop_all_idle ())

let close pool =
  if Atomic.compare_and_set pool.closed false true then
    if not (Atomic.get pool.draining) then
      drain pool ~timeout_s:pool.config.disconnect_timeout_s

let with_pool ~sw ~clock ~stdenv ~(config : config) f =
  let dialect =
    match Dialect.of_uri config.uri with
    | Ok d -> d
    | Error msg -> invalid_arg ("Camavel_db.Pool.with_pool: " ^ msg)
  in
  (match dialect with
  | Dialect.Sqlite -> check_sqlite_version (Sqlite3.sqlite_version ())
  | Dialect.Postgres -> ());
  let clock_res = (clock :> float Eio.Time.clock_ty Eio.Resource.t) in
  let caqti_env = (stdenv :> Caqti_eio.stdenv) in
  let st =
    {
      sw;
      clock = clock_res;
      stdenv = caqti_env;
      slots = Eio.Semaphore.make (max 1 config.max_size);
      mu = Eio.Mutex.create ();
      drain_cond = Eio.Condition.create ();
      idle_conns = [];
      in_use = 0;
      poisoned_total = 0;
    }
  in
  let pool =
    {
      config = { config with max_size = max 1 config.max_size };
      dialect;
      draining = Atomic.make false;
      closed = Atomic.make false;
      active_txs = Atomic.make 0;
      impl = Live st;
    }
  in
  Eio.Switch.on_release sw (fun () -> Eio.Cancel.protect (fun () -> close pool));
  Fun.protect
    ~finally:(fun () -> Eio.Cancel.protect (fun () -> close pool))
    (fun () -> f pool)

let with_connection pool f =
  check_nested_guard pool ~attempted_op:"Camavel_db.Pool.with_connection";
  with_slot pool (fun conn poisoned ->
      try f conn
      with exn ->
        poisoned := true;
        raise exn)

module Internal = struct
  let active_tx_key = active_tx_key
  let check_nested_guard = check_nested_guard
  let with_slot = with_slot
  let with_timeout_slot = with_timeout_slot

  let clock pool =
    match pool.impl with
    | Live st -> st.clock
    | Mock -> invalid_arg "Camavel_db.Pool: mock pool has no clock"

  let config pool = pool.config
  let incr_active_txs pool = Atomic.incr pool.active_txs
  let decr_active_txs pool = Atomic.decr pool.active_txs
  let exec_oneshot = exec_oneshot_conn
  let check_sqlite_version version_number = check_sqlite_version version_number
end

module Admin = struct
  let pg_pct_encoder =
    Uri.pct_encoder ~query_value:(`Custom (`Query_value, "", "=")) ()

  let pg_conninfo_of_uri uri = Uri.to_string ~pct_encoder:pg_pct_encoder uri

  let with_pg_conn ~conninfo f =
    try
      let conn = new Postgresql.connection ~conninfo () in
      if conn#status <> Postgresql.Ok then (
        let msg = String.trim conn#error_message in
        conn#finish;
        Error ("PostgreSQL connection error: " ^ msg))
      else
        Fun.protect
          ~finally:(fun () -> try conn#finish with _ -> ())
          (fun () -> f conn)
    with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | Postgresql.Error err -> Error (Postgresql.string_of_error err)
    | exn -> Error (Printexc.to_string exn)

  let pg_exec ~conninfo sql =
    with_pg_conn ~conninfo (fun conn ->
        let res = conn#exec sql in
        match res#status with
        | Postgresql.Command_ok | Postgresql.Tuples_ok -> Ok ()
        | _ -> Error (String.trim res#error))

  let pg_query_int ~conninfo sql =
    with_pg_conn ~conninfo (fun conn ->
        let res = conn#exec sql in
        match res#status with
        | Postgresql.Tuples_ok when res#ntuples > 0 && res#nfields > 0 -> (
            match int_of_string_opt (String.trim (res#getvalue 0 0)) with
            | Some n -> Ok n
            | None ->
                Error
                  ("Expected integer result from PostgreSQL, got: "
                 ^ res#getvalue 0 0))
        | Postgresql.Tuples_ok -> Error "PostgreSQL query returned zero rows"
        | _ -> Error (String.trim res#error))

  let pg_count_backends ~conninfo ~application_name =
    let sql =
      Printf.sprintf
        "SELECT count(*)::int FROM pg_stat_activity WHERE application_name = \
         '%s' AND pid <> pg_backend_pid()"
        (escape_sql_literal application_name)
    in
    pg_query_int ~conninfo sql

  let pg_count_idle_in_tx ~conninfo ~application_name =
    let sql =
      Printf.sprintf
        "SELECT count(*)::int FROM pg_stat_activity WHERE application_name = \
         '%s' AND state = 'idle in transaction' AND pid <> pg_backend_pid()"
        (escape_sql_literal application_name)
    in
    pg_query_int ~conninfo sql

  let sqlite_file_path_of_uri uri =
    let s = Uri.to_string uri in
    let lower = String.lowercase_ascii s in
    if lower = "sqlite3::memory:" || lower = "sqlite::memory:" then ":memory:"
    else
      let strip_query str =
        match String.index_opt str '?' with
        | Some i -> String.sub str 0 i
        | None -> str
      in
      let strip_prefix prefix str =
        if String.starts_with ~prefix str then
          Some
            (String.sub str (String.length prefix)
               (String.length str - String.length prefix))
        else None
      in
      let without_scheme =
        match strip_prefix "sqlite3://" s with
        | Some rest -> rest
        | None -> (
            match strip_prefix "sqlite://" s with
            | Some rest -> rest
            | None -> Uri.path uri)
      in
      let cleaned = strip_query without_scheme |> Uri.pct_decode in
      if cleaned = "" then ":memory:" else cleaned

  let sqlite_exec_statements ~file_path stmts =
    try
      let db = Sqlite3.db_open file_path in
      Fun.protect
        ~finally:(fun () -> ignore (Sqlite3.db_close db))
        (fun () ->
          let rec run = function
            | [] -> Ok ()
            | sql :: rest -> (
                match Sqlite3.exec db sql with
                | Sqlite3.Rc.OK -> run rest
                | rc ->
                    Error
                      (Printf.sprintf "SQLite error (%s): %s in statement: %s"
                         (Sqlite3.Rc.to_string rc) (Sqlite3.errmsg db) sql))
          in
          run
            ("PRAGMA foreign_keys = ON" :: "PRAGMA journal_mode = WAL"
           :: "PRAGMA synchronous = NORMAL" :: "PRAGMA busy_timeout = 5000"
           :: stmts))
    with
    | Eio.Cancel.Cancelled _ as exn -> raise exn
    | exn -> Error (Printexc.to_string exn)
end
