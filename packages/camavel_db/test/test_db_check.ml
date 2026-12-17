(* Verifies Camavel_db.Db_check.run positive pass, 4 PG negative mutations +
   1 SQLite negative mutation, and camavel db:check --json CLI exit codes. *)

let migrations_dir () =
  let candidates =
    [
      "starter/database/migrations";
      "../../../starter/database/migrations";
      "../../starter/database/migrations";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some d -> d
  | None -> failwith "Could not locate starter/database/migrations"

let find_exe candidates =
  match List.find_opt Sys.file_exists candidates with
  | Some p -> p
  | None ->
      failwith
        ("Could not locate executable among: " ^ String.concat ", " candidates)

let run_proc exe args =
  let argv = Array.of_list (exe :: args) in
  let ic_out, oc_in, ic_err =
    Unix.open_process_args_full exe argv (Unix.environment ())
  in
  close_out oc_in;
  let read_all ic =
    let buf = Buffer.create 512 in
    (try
       while true do
         Buffer.add_string buf (input_line ic);
         Buffer.add_char buf '\n'
       done
     with End_of_file -> ());
    Buffer.contents buf
  in
  let out_s = read_all ic_out in
  let err_s = read_all ic_err in
  let rc =
    match Unix.close_process_full (ic_out, oc_in, ic_err) with
    | Unix.WEXITED c -> c
    | Unix.WSIGNALED s | Unix.WSTOPPED s -> 128 + s
  in
  (rc, out_s, err_s)

let make_entry ~dialects ~name ~module_path req =
  Camavel_db.Query_registry.Entry { name; module_path; dialects; request = req }

let skip_sqlite_message label =
  Printf.eprintf
    "SKIP: %s omits SQLite coverage because linked SQLite %s is older than %s \
     (RETURNING is required)\n\
     %!"
    label
    (Camavel_db.Pool.sqlite_version ())
    Camavel_db.Pool.sqlite_minimum_version

let test_positive_and_5_negative_mutations () =
  let mdir = migrations_dir () in
  let run ~pg_uri ~sq_uri_opt =
    (* Positive check on valid PG + SQLite queries *)
    let good_entries =
      [
        make_entry ~dialects:`Postgres_only ~name:"Test.insert_user_pg"
          ~module_path:"test/good.ml"
          Caqti_request.Infix.(
            Caqti_type.(t4 string string string (option string))
            ->. Caqti_type.unit
            @@ "INSERT INTO users (id, email, password_hash, \
                email_verified_at) VALUES (?::uuid, ?, ?, \
                ?::text::timestamptz)");
        make_entry ~dialects:`Both ~name:"Test.count_posts"
          ~module_path:"test/good.ml"
          Caqti_request.Infix.(
            (Caqti_type.unit ->! Caqti_type.int64)
            @@ "SELECT COUNT(*) FROM posts");
      ]
      @
      match sq_uri_opt with
      | Some _ ->
          [
            make_entry ~dialects:`Sqlite_only ~name:"Test.find_user_sqlite"
              ~module_path:"test/good.ml"
              Caqti_request.Infix.(
                (Caqti_type.string ->? Caqti_type.(t2 string string))
                @@ "SELECT id, email FROM users WHERE email = ?");
          ]
      | None -> []
    in
    (match
       Camavel_db.Db_check.run ~database_url:pg_uri ?sqlite_url:sq_uri_opt
         ~entries:good_entries ()
     with
    | Error msg -> Alcotest.fail ("Positive db_check error: " ^ msg)
    | Ok rep ->
        Alcotest.(check bool) "positive passed" true rep.passed;
        Alcotest.(check int) "positive failed_count = 0" 0 rep.failed_count;
        Alcotest.(check int) "positive checked = 2" 2 rep.checked_count;
        Alcotest.(check int)
          "positive sqlite_checked matches SQLite availability"
          (if Option.is_some sq_uri_opt then 2 else 0)
          rep.sqlite_checked_count);

    (* 1. PG missing column (SQLSTATE 42703 -> Prepare_failed) *)
    let mut_missing_col =
      make_entry ~dialects:`Postgres_only ~name:"Mut.missing_col"
        ~module_path:"test/mut_missing_col.ml"
        Caqti_request.Infix.(
          (Caqti_type.unit ->* Caqti_type.string)
          @@ "SELECT ghost_column FROM posts")
    in
    (* 2. PG result column count mismatch *)
    let mut_col_count =
      make_entry ~dialects:`Postgres_only ~name:"Mut.col_count"
        ~module_path:"test/mut_col_count.ml"
        Caqti_request.Infix.(
          (Caqti_type.unit ->* Caqti_type.(t2 string string))
          @@ "SELECT id::text, slug, title FROM posts")
    in
    (* 3. PG parameter OID mismatch (passing int4 to UUID/TEXT or ?::timestamptz for string) *)
    let mut_param_oid =
      make_entry ~dialects:`Postgres_only ~name:"Mut.param_oid"
        ~module_path:"test/mut_param_oid.ml"
        Caqti_request.Infix.(
          (Caqti_type.(t2 string (option string)) ->. Caqti_type.unit)
          @@ "UPDATE users SET email_verified_at = ?::timestamptz WHERE email \
              = ?")
    in
    (* 4. PG result column OID mismatch (version is int4, expected string) *)
    let mut_col_oid =
      make_entry ~dialects:`Postgres_only ~name:"Mut.col_oid"
        ~module_path:"test/mut_col_oid.ml"
        Caqti_request.Infix.(
          (Caqti_type.unit ->* Caqti_type.(t2 string string))
          @@ "SELECT slug, version FROM posts")
    in
    (* 5. SQLite missing column mutation *)
    let mut_sqlite_missing =
      make_entry ~dialects:`Sqlite_only ~name:"Mut.sqlite_missing_col"
        ~module_path:"test/mut_sqlite.ml"
        Caqti_request.Infix.(
          (Caqti_type.unit ->* Caqti_type.string)
          @@ "SELECT no_such_sqlite_col FROM posts")
    in
    let cases =
      [
        (mut_missing_col, "prepare_failed", None, "42703");
        (mut_col_count, "column_count_mismatch", None, "3");
        (mut_param_oid, "param_type_mismatch", Some 1, "timestamptz");
        (mut_col_oid, "column_type_mismatch", Some 2, "int4");
      ]
      @
      match sq_uri_opt with
      | Some _ ->
          [ (mut_sqlite_missing, "sqlite_prepare_failed", None, "sqlite") ]
      | None -> []
    in
    List.iter
      (fun (entry, expected_kind, expected_pos, expected_actual_sub) ->
        match
          Camavel_db.Db_check.run ~database_url:pg_uri ?sqlite_url:sq_uri_opt
            ~entries:[ entry ] ()
        with
        | Error msg -> Alcotest.fail ("Mutation run error: " ^ msg)
        | Ok rep ->
            Alcotest.(check bool)
              ("mutation failed: " ^ expected_kind)
              false rep.passed;
            Alcotest.(check int) "failedCount = 1" 1 rep.failed_count;
            let json = Camavel_db.Db_check.report_to_yojson rep in
            let open Yojson.Safe.Util in
            let r0 = member "results" json |> index 0 in
            let iss0 = member "issues" r0 |> index 0 in
            Alcotest.(check string)
              "issue kind" expected_kind
              (member "kind" iss0 |> to_string);
            let actual_pos =
              match member "position" iss0 with
              | `Null -> None
              | `Int p -> Some p
              | _ -> None
            in
            Alcotest.(check (option int))
              "issue position" expected_pos actual_pos;
            let actual_s = member "actual" iss0 |> to_string in
            let has_sub s sub =
              let sl = String.length s and subl = String.length sub in
              let rec find i =
                if i + subl > sl then false
                else if String.sub s i subl = sub then true
                else find (i + 1)
              in
              find 0
            in
            Alcotest.(check bool)
              (Printf.sprintf "actual %S contains %S" actual_s
                 expected_actual_sub)
              true
              (has_sub actual_s expected_actual_sub);
            Alcotest.(check bool)
              "expected non-empty" true
              (String.length (member "expected" iss0 |> to_string) > 0);
            Alcotest.(check bool)
              "name present" true
              (String.length (member "name" r0 |> to_string) > 0);
            Alcotest.(check bool)
              "modulePath present" true
              (String.length (member "modulePath" r0 |> to_string) > 0))
      cases
  in
  Camavel_test.Db_harness.with_postgres_pool ~migrations_dir:mdir
    (fun _pg_pool pg_uri ->
      if Camavel_test.Db_harness.sqlite_supports_returning () then
        Camavel_test.Db_harness.with_sqlite_pool ~migrations_dir:mdir
          (fun _sq_pool sq_uri -> run ~pg_uri ~sq_uri_opt:(Some sq_uri))
      else (
        skip_sqlite_message "db_check mutation test";
        run ~pg_uri ~sq_uri_opt:None))

let test_cli_db_check_end_to_end () =
  let mdir = migrations_dir () in
  let camavel_exe =
    find_exe
      [
        "../../camavel_cli/bin/main.exe";
        "_build/default/packages/camavel_cli/bin/main.exe";
      ]
  in
  let starter_exe =
    find_exe
      [ "../../../starter/bin/main.exe"; "_build/default/starter/bin/main.exe" ]
  in
  let run ~pg_uri ~sq_uri_opt =
    let pg_str = Camavel_db.Pool.Admin.pg_conninfo_of_uri pg_uri in
    let sq_str_opt = Option.map Uri.to_string sq_uri_opt in
    let sqlite_args =
      match sq_str_opt with
      | Some sq_str -> [ "--sqlite-url"; sq_str ]
      | None -> []
    in
    let db_check_args =
      [ "db:check"; "--database-url"; pg_str ]
      @ sqlite_args
      @ [ "--app-bin"; starter_exe; "--json" ]
    in
    (* 1. Passing end-to-end check via camavel CLI -> exit 0 *)
    let rc, out_s, _err_s = run_proc camavel_exe db_check_args in
    Alcotest.(check int) "camavel db:check exits 0" 0 rc;
    let json = Yojson.Safe.from_string (String.trim out_s) in
    let open Yojson.Safe.Util in
    Alcotest.(check int)
      "schemaVersion = 1" 1
      (member "schemaVersion" json |> to_int);
    Alcotest.(check string)
      "command = db:check" "db:check"
      (member "command" json |> to_string);
    let data = member "data" json in
    Alcotest.(check bool) "passed = true" true (member "passed" data |> to_bool);
    Alcotest.(check int)
      "failedCount = 0" 0
      (member "failedCount" data |> to_int);
    Alcotest.(check bool)
      "checkedCount >= 10" true
      (member "checkedCount" data |> to_int >= 10);
    (match sq_str_opt with
    | Some _ ->
        Alcotest.(check bool)
          "sqliteCheckedCount >= 10" true
          (member "sqliteCheckedCount" data |> to_int >= 10)
    | None ->
        Alcotest.(check int)
          "sqliteCheckedCount = 0 without SQLite" 0
          (member "sqliteCheckedCount" data |> to_int));

    (* 2. Passing sqlite3:// as --database-url fails fast with exit 2 *)
    let primary_sqlite_url =
      Option.value sq_str_opt
        ~default:
          ("sqlite3://"
          ^ Filename.concat
              (Filename.get_temp_dir_name ())
              "camavel_db_check_primary.sqlite3")
    in
    let rc_sq, _out_sq, _err_sq =
      run_proc camavel_exe
        [
          "db:check";
          "--database-url";
          primary_sqlite_url;
          "--app-bin";
          starter_exe;
          "--json";
        ]
    in
    Alcotest.(check int) "sqlite URI on --database-url exits 2" 2 rc_sq;

    (* 3. Dropping a column on live PG schema makes camavel db:check --json exit 5 *)
    (match
       Camavel_db.Pool.Admin.pg_exec ~conninfo:pg_str
         "ALTER TABLE posts DROP COLUMN subtitle"
     with
    | Ok () -> ()
    | Error msg -> Alcotest.fail ("ALTER TABLE failed: " ^ msg));
    let rc_fail, out_fail, _err_fail = run_proc camavel_exe db_check_args in
    Alcotest.(check int)
      "camavel db:check exits 5 on schema drift/missing column" 5 rc_fail;
    let fail_json = Yojson.Safe.from_string (String.trim out_fail) in
    let fail_data = member "data" fail_json in
    Alcotest.(check bool)
      "passed = false" false
      (member "passed" fail_data |> to_bool);
    Alcotest.(check bool)
      "failedCount > 0" true
      (member "failedCount" fail_data |> to_int > 0)
  in
  Camavel_test.Db_harness.with_postgres_pool ~migrations_dir:mdir
    (fun _pg_pool pg_uri ->
      if Camavel_test.Db_harness.sqlite_supports_returning () then
        Camavel_test.Db_harness.with_sqlite_pool ~migrations_dir:mdir
          (fun _sq_pool sq_uri -> run ~pg_uri ~sq_uri_opt:(Some sq_uri))
      else (
        skip_sqlite_message "db_check CLI test";
        run ~pg_uri ~sq_uri_opt:None))

let () =
  Alcotest.run "db_check"
    [
      ( "mutations",
        [
          Alcotest.test_case "positive check + 5 negative PG & SQLite mutations"
            `Quick test_positive_and_5_negative_mutations;
        ] );
      ( "cli",
        [
          Alcotest.test_case
            "camavel db:check --json exit 0, exit 2 (sqlite primary), exit 5 \
             (mismatch)"
            `Quick test_cli_db_check_end_to_end;
        ] );
    ]
