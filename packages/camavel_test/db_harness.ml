type pg_isolation = Disposable_schema | Disposable_database

let default_pg_admin_url =
  "postgresql://postgres:postgres@127.0.0.1:5432/postgres"

let unique_counter = Atomic.make 0

let next_unique_suffix () =
  let n = Atomic.fetch_and_add unique_counter 1 + 1 in
  Printf.sprintf "%d_%d_%d" (Unix.getpid ())
    (int_of_float (Unix.gettimeofday () *. 1000.0) mod 1_000_000)
    n

let read_file path =
  let ic = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in_noerr ic)
    (fun () ->
      let len = in_channel_length ic in
      really_input_string ic len)

let split_sql_statements sql =
  let len = String.length sql in
  let buf = Buffer.create 256 in
  let stmts = ref [] in
  let flush () =
    let s = String.trim (Buffer.contents buf) in
    Buffer.clear buf;
    if s <> "" then stmts := s :: !stmts
  in
  let starts_dollar_tag i =
    if i >= len || sql.[i] <> '$' then None
    else
      let rec scan j =
        if j >= len then None
        else if sql.[j] = '$' then Some (String.sub sql i (j - i + 1))
        else
          match sql.[j] with
          | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' -> scan (j + 1)
          | _ -> None
      in
      scan (i + 1)
  in
  let rec loop i =
    if i >= len then flush ()
    else
      let c = sql.[i] in
      if c = '-' && i + 1 < len && sql.[i + 1] = '-' then
        let rec skip_line j =
          if j >= len then j
          else if sql.[j] = '\n' then j + 1
          else skip_line (j + 1)
        in
        loop (skip_line (i + 2))
      else if c = '/' && i + 1 < len && sql.[i + 1] = '*' then
        let rec skip_block j =
          if j + 1 >= len then len
          else if sql.[j] = '*' && sql.[j + 1] = '/' then j + 2
          else skip_block (j + 1)
        in
        loop (skip_block (i + 2))
      else if c = '\'' then (
        Buffer.add_char buf c;
        let rec in_sq j =
          if j >= len then j
          else if sql.[j] = '\'' then (
            Buffer.add_char buf '\'';
            if j + 1 < len && sql.[j + 1] = '\'' then (
              Buffer.add_char buf '\'';
              in_sq (j + 2))
            else j + 1)
          else (
            Buffer.add_char buf sql.[j];
            in_sq (j + 1))
        in
        loop (in_sq (i + 1)))
      else if c = '"' then (
        Buffer.add_char buf c;
        let rec in_dq j =
          if j >= len then j
          else if sql.[j] = '"' then (
            Buffer.add_char buf '"';
            if j + 1 < len && sql.[j + 1] = '"' then (
              Buffer.add_char buf '"';
              in_dq (j + 2))
            else j + 1)
          else (
            Buffer.add_char buf sql.[j];
            in_dq (j + 1))
        in
        loop (in_dq (i + 1)))
      else if c = '$' then (
        match starts_dollar_tag i with
        | None ->
            Buffer.add_char buf c;
            loop (i + 1)
        | Some tag ->
            let tlen = String.length tag in
            Buffer.add_string buf tag;
            let rec in_dollar j =
              if j >= len then j
              else if j + tlen <= len && String.sub sql j tlen = tag then (
                Buffer.add_string buf tag;
                j + tlen)
              else (
                Buffer.add_char buf sql.[j];
                in_dollar (j + 1))
            in
            loop (in_dollar (i + tlen)))
      else if c = ';' then (
        flush ();
        loop (i + 1))
      else (
        Buffer.add_char buf c;
        loop (i + 1))
  in
  loop 0;
  List.rev !stmts

let is_four_digits s =
  String.length s >= 5
  && s.[4] = '_'
  &&
  let ok = ref true in
  for i = 0 to 3 do
    if s.[i] < '0' || s.[i] > '9' then ok := false
  done;
  !ok

let ends_with ~suffix s =
  let sl = String.length s in
  let sufl = String.length suffix in
  sl >= sufl && String.sub s (sl - sufl) sufl = suffix

let strip_suffix ~suffix s =
  String.sub s 0 (String.length s - String.length suffix)

let migration_files_for_dialect ~migrations_dir (dialect : Camavel_db.Dialect.t)
    =
  if not (Sys.file_exists migrations_dir && Sys.is_directory migrations_dir)
  then
    invalid_arg
      (Printf.sprintf
         "Camavel_test.Db_harness: migrations_dir %S does not exist"
         migrations_dir);
  let entries = Sys.readdir migrations_dir |> Array.to_list in
  let base_files =
    entries
    |> List.filter (fun name ->
        is_four_digits name
        && ends_with ~suffix:".sql" name
        && (not (ends_with ~suffix:".sqlite.sql" name))
        && not (ends_with ~suffix:".postgres.sql" name))
    |> List.sort String.compare
  in
  List.map
    (fun base ->
      let stem = strip_suffix ~suffix:".sql" base in
      let override =
        match dialect with
        | Camavel_db.Dialect.Sqlite -> stem ^ ".sqlite.sql"
        | Camavel_db.Dialect.Postgres -> stem ^ ".postgres.sql"
      in
      let override_path = Filename.concat migrations_dir override in
      if Sys.file_exists override_path then override_path
      else Filename.concat migrations_dir base)
    base_files

let apply_migrations_dir ~sw:_ ~stdenv:_ ~migrations_dir ~uri =
  let dialect =
    match Camavel_db.Dialect.of_uri uri with
    | Ok d -> d
    | Error msg -> invalid_arg ("Camavel_test.Db_harness: " ^ msg)
  in
  let files = migration_files_for_dialect ~migrations_dir dialect in
  match dialect with
  | Camavel_db.Dialect.Sqlite -> (
      let file_path = Camavel_db.Pool.Admin.sqlite_file_path_of_uri uri in
      let all_stmts =
        List.concat_map (fun p -> split_sql_statements (read_file p)) files
      in
      match
        Camavel_db.Pool.Admin.sqlite_exec_statements ~file_path all_stmts
      with
      | Ok () -> ()
      | Error msg ->
          failwith
            (Printf.sprintf
               "Camavel_test.Db_harness: SQLite migration failed: %s" msg))
  | Camavel_db.Dialect.Postgres ->
      let conninfo = Camavel_db.Pool.Admin.pg_conninfo_of_uri uri in
      List.iter
        (fun path ->
          let stmts = split_sql_statements (read_file path) in
          List.iter
            (fun stmt ->
              match Camavel_db.Pool.Admin.pg_exec ~conninfo stmt with
              | Ok () -> ()
              | Error msg ->
                  failwith
                    (Printf.sprintf
                       "Camavel_test.Db_harness: PostgreSQL migration %s \
                        failed: %s"
                       (Filename.basename path) msg))
            stmts)
        files

let remove_if_exists path =
  if Sys.file_exists path then try Sys.remove path with _ -> ()

let with_sqlite_pool ?(max_size = 4) ?migrations_dir fn =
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
          remove_if_exists (db_path ^ "-shm"))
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

let resolve_pg_admin_url ?admin_url () =
  match admin_url with
  | Some u when String.length (String.trim u) > 0 -> String.trim u
  | _ -> (
      match Sys.getenv_opt "CAMAVEL_TEST_PG_URL" with
      | Some u when String.length (String.trim u) > 0 -> String.trim u
      | _ -> default_pg_admin_url)

let with_postgres_pool ?admin_url ?(isolation = Disposable_schema)
    ?(max_size = 4) ?migrations_dir fn =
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
