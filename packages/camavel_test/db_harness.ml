type pg_isolation = Disposable_schema | Disposable_database

let default_pg_admin_url =
  "postgresql://postgres:postgres@127.0.0.1:5432/postgres"

let unique_counter = Atomic.make 0

let next_unique_suffix () =
  let n = Atomic.fetch_and_add unique_counter 1 + 1 in
  Printf.sprintf "%d_%d_%d" (Unix.getpid ())
    (int_of_float (Unix.gettimeofday () *. 1000.0) mod 1_000_000)
    n

let apply_migrations_dir ~sw ~(stdenv : Eio_unix.Stdenv.base) ~migrations_dir
    ~uri =
  let config =
    { Camavel_migrations.Runner.default_config with migrations_dir }
  in
  let env =
    (stdenv
      :> < clock : float Eio.Time.clock_ty Eio.Resource.t
         ; mono_clock : Eio.Time.Mono.ty Eio.Resource.t
         ; net : [ `Generic ] Eio.Net.ty Eio.Resource.t >)
  in
  match Camavel_migrations.Runner.up ~sw ~env ~database_url:uri ~config with
  | Ok _ -> ()
  | Error err ->
      failwith
        (Printf.sprintf "Camavel_test.Db_harness: migration error: %s"
           (Camavel_migrations.Runner.error_to_string err))

let remove_if_exists path =
  if Sys.file_exists path then try Sys.remove path with _ -> ()

let sqlite_version () = Camavel_db.Pool.sqlite_version ()
let sqlite_supports_returning () = Camavel_db.Pool.sqlite_version_supported ()

let skip_unless_sqlite_returning () =
  if not (sqlite_supports_returning ()) then (
    Printf.eprintf
      "Camavel_test.Db_harness: skipping SQLite test because linked SQLite %s \
       is older than %s (RETURNING is required)\n\
       %!"
      (sqlite_version ()) Camavel_db.Pool.sqlite_minimum_version;
    Alcotest.skip ())

let with_sqlite_pool ?(max_size = 4) ?migrations_dir fn =
  skip_unless_sqlite_returning ();
  Harness.run_eio (fun stdenv ->
      let suffix = next_unique_suffix () in
      let db_path =
        Filename.concat
          (Filename.get_temp_dir_name ())
          (Printf.sprintf "camavel_test_%s.sqlite3" suffix)
      in
      let uri = Uri.of_string ("sqlite3://" ^ db_path) in
      Fun.protect
        ~finally:(fun () ->
          remove_if_exists db_path;
          remove_if_exists (db_path ^ "-wal");
          remove_if_exists (db_path ^ "-shm");
          remove_if_exists (db_path ^ ".migrate.lock"))
        (fun () ->
          Eio.Switch.run (fun sw ->
              (match migrations_dir with
              | None -> ()
              | Some dir ->
                  apply_migrations_dir ~sw ~stdenv ~migrations_dir:dir ~uri);
              let config = Camavel_db.Pool.default_config ~max_size uri in
              Camavel_db.Pool.with_pool ~sw ~clock:(Eio.Stdenv.clock stdenv)
                ~stdenv ~config (fun pool ->
                  Fun.protect
                    ~finally:(fun () ->
                      Eio.Cancel.protect (fun () ->
                          Camavel_db.Pool.drain pool ~timeout_s:1.0;
                          Camavel_db.Pool.close pool))
                    (fun () -> fn pool uri)))))

let is_pg_url s =
  let t = String.lowercase_ascii (String.trim s) in
  String.starts_with ~prefix:"postgres://" t
  || String.starts_with ~prefix:"postgresql://" t

let first_pg_env () =
  let rec pick = function
    | [] -> None
    | k :: rest -> (
        match Sys.getenv_opt k with
        | Some u when is_pg_url u -> Some (String.trim u)
        | _ -> pick rest)
  in
  pick
    [
      "CAMAVEL_TEST_PG_URL";
      "TEST_PG_ADMIN_URL";
      "TEST_DATABASE_URL";
      "DATABASE_URL";
    ]

let resolve_pg_admin_url ?admin_url () =
  match admin_url with
  | Some u when String.length (String.trim u) > 0 -> String.trim u
  | _ -> Option.value (first_pg_env ()) ~default:default_pg_admin_url

let postgres_required () =
  Option.is_some (first_pg_env ())
  ||
  match Sys.getenv_opt "CAMAVEL_REQUIRE_PG" with
  | Some ("1" | "true" | "TRUE") -> true
  | _ -> false

let postgres_available ?admin_url () =
  let conninfo = resolve_pg_admin_url ?admin_url () in
  match Camavel_db.Pool.Admin.pg_exec ~conninfo "SELECT 1" with
  | Ok () -> true
  | Error _ -> false

let skip_unless_postgres ?admin_url () =
  if (not (postgres_required ())) && not (postgres_available ?admin_url ()) then
    Alcotest.skip ()

let with_postgres_pool ?admin_url ?(isolation = Disposable_schema)
    ?(max_size = 4) ?migrations_dir fn =
  skip_unless_postgres ?admin_url ();
  Harness.run_eio (fun stdenv ->
      let admin_str = resolve_pg_admin_url ?admin_url () in
      let admin_uri = Uri.of_string admin_str in
      let suffix = next_unique_suffix () in
      let ident = "camavel_test_" ^ suffix in
      let app_name = "camavel_harness_" ^ suffix in
      let setup_sql, target_uri, cleanup_sql =
        match isolation with
        | Disposable_schema ->
            let target =
              Uri.add_query_param' admin_uri
                ("options", "-c search_path=" ^ ident)
            in
            ( Printf.sprintf "CREATE SCHEMA \"%s\"" ident,
              target,
              Printf.sprintf "DROP SCHEMA IF EXISTS \"%s\" CASCADE" ident )
        | Disposable_database ->
            let target = Uri.with_path admin_uri ("/" ^ ident) in
            ( Printf.sprintf "CREATE DATABASE \"%s\"" ident,
              target,
              Printf.sprintf "DROP DATABASE IF EXISTS \"%s\"" ident )
      in
      (match Camavel_db.Pool.Admin.pg_exec ~conninfo:admin_str setup_sql with
      | Ok () -> ()
      | Error msg ->
          failwith
            (Printf.sprintf
               "Camavel_test.Db_harness: could not create isolated PostgreSQL \
                target %s: %s"
               ident msg));
      let idle_in_tx_count = ref 0 in
      Fun.protect
        ~finally:(fun () ->
          ignore (Camavel_db.Pool.Admin.pg_exec ~conninfo:admin_str cleanup_sql))
        (fun () ->
          let result =
            Eio.Switch.run (fun sw ->
                (match migrations_dir with
                | None -> ()
                | Some dir ->
                    apply_migrations_dir ~sw ~stdenv ~migrations_dir:dir
                      ~uri:target_uri);
                let config =
                  Camavel_db.Pool.default_config ~max_size
                    ~application_name:app_name target_uri
                in
                Camavel_db.Pool.with_pool ~sw ~clock:(Eio.Stdenv.clock stdenv)
                  ~stdenv ~config (fun pool ->
                    Fun.protect
                      ~finally:(fun () ->
                        Eio.Cancel.protect (fun () ->
                            Camavel_db.Pool.drain pool ~timeout_s:1.0;
                            Camavel_db.Pool.close pool))
                      (fun () -> fn pool target_uri)))
          in
          (match
             Camavel_db.Pool.Admin.pg_count_idle_in_tx ~conninfo:admin_str
               ~application_name:app_name
           with
          | Ok n -> idle_in_tx_count := n
          | Error _ -> ());
          if !idle_in_tx_count > 0 then
            failwith
              (Printf.sprintf
                 "Camavel_test.Db_harness: %d idle-in-transaction PostgreSQL \
                  session(s) leaked for %s"
                 !idle_in_tx_count app_name);
          result))

let dual_dialect_cases ?migrations_dir name fn =
  [
    Alcotest.test_case (name ^ " [sqlite]") `Quick (fun () ->
        with_sqlite_pool ?migrations_dir (fun pool _uri ->
            fn Camavel_db.Dialect.Sqlite pool));
    Alcotest.test_case (name ^ " [postgres]") `Quick (fun () ->
        with_postgres_pool ?migrations_dir (fun pool _uri ->
            fn Camavel_db.Dialect.Postgres pool));
  ]
