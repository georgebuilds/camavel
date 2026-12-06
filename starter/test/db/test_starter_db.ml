(* Verifies Camavel_test.Db_harness across SQLite 3 WAL and PostgreSQL 16:
   Starter_app.Models.{Accounts,Publishing} (optimistic version conflict +
   Duplicate_slug), idempotent Database_seeder.run, Factories, and clean
   teardown of temporary SQLite WAL files and disposable PostgreSQL schemas. *)

let migrations_dir () =
  let candidates =
    [
      "starter/database/migrations";
      "../../database/migrations";
      "../database/migrations";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some d -> d
  | None -> failwith "Could not locate starter/database/migrations"

let must_ok = function Ok v -> v | Error msg -> Alcotest.fail msg

let test_models_seeder_and_factories dialect pool =
  Starter_test_support.Factories.reset_sequences ();
  (* 1. Idempotent Database_seeder.run across two invocations *)
  let s1 = must_ok (Starter_app.Seeders.Database_seeder.run pool) in
  let s2 = must_ok (Starter_app.Seeders.Database_seeder.run pool) in
  Alcotest.(check int) "first seed users" 2 s1.users_ensured;
  Alcotest.(check int) "first seed posts" 2 s1.posts_ensured;
  Alcotest.(check int) "second seed users idempotent" 2 s2.users_ensured;
  Alcotest.(check int) "second seed posts idempotent" 2 s2.posts_ensured;

  (* 2. Factories create distinct users & posts *)
  let u1 = Starter_test_support.Factories.User_factory.create pool in
  let u2 = Starter_test_support.Factories.User_factory.create pool in
  Alcotest.(check bool)
    "distinct users" false
    (Starter_shared.Ids.User_id.equal u1.id u2.id);
  let p1 =
    Starter_test_support.Factories.Post_factory.create ~author_id:u1.id
      ~slug:"first-slug" ~title:"First" ~subtitle:(Some "Sub 1")
      ~status:(`Published "2026-01-12T00:00:00Z") pool
  in
  let p2 =
    Starter_test_support.Factories.Post_factory.create ~author_id:u2.id
      ~slug:"second-slug" ~title:"Second" pool
  in
  Alcotest.(check int32) "initial version = 1" 1l p1.version;

  (* 3. Duplicate_slug on create_post_tx *)
  let dup_create =
    Camavel_db.Tx.transaction pool (fun tx ->
        let dup_id =
          must_ok
            (Starter_shared.Ids.Post_id.of_string
               "90000000-0000-4000-8000-000000000099")
        in
        Starter_app.Models.Publishing.create_post_tx tx ~id:dup_id
          ~team_slug:p1.team_slug ~author_id:u1.id ~slug:"first-slug"
          ~title:"Dup" ~subtitle:None ~body:"Body" ~status:`Draft)
  in
  Alcotest.(check bool)
    "create_post_tx duplicate slug returns Error Duplicate_slug" true
    (dup_create = Error `Duplicate_slug);

  (* 4. Optimistic update_post_tx increments version, rejects stale version & duplicate slug *)
  let updated =
    must_ok
      (match
         Camavel_db.Tx.transaction pool (fun tx ->
             Starter_app.Models.Publishing.update_post_tx tx ~post_id:p1.id
               ~expected_version:1l ~slug:"first-slug" ~title:"First Updated"
               ~subtitle:(Some "Updated subtitle") ~body:"New body")
       with
      | Ok p -> Ok p
      | Error _ -> Error "expected update ok")
  in
  Alcotest.(check int32) "updated version = 2" 2l updated.version;
  Alcotest.(check string) "updated title" "First Updated" updated.title;

  let stale =
    Camavel_db.Tx.transaction pool (fun tx ->
        Starter_app.Models.Publishing.update_post_tx tx ~post_id:p1.id
          ~expected_version:1l ~slug:"first-slug" ~title:"Stale" ~subtitle:None
          ~body:"Stale")
  in
  Alcotest.(check bool)
    "stale version returns Version_conflict" true
    (stale = Error `Version_conflict);

  let dup_update =
    Camavel_db.Tx.transaction pool (fun tx ->
        Starter_app.Models.Publishing.update_post_tx tx ~post_id:p2.id
          ~expected_version:1l ~slug:"first-slug" ~title:"Collision"
          ~subtitle:None ~body:"Collision")
  in
  Alcotest.(check bool)
    "update colliding slug returns Duplicate_slug" true
    (dup_update = Error `Duplicate_slug);

  (* 5. Scopes + find_post_or_fail + Notify_post_published job enqueue *)
  let scope =
    Camavel_db.Query.Scope.all
      [
        Starter_app.Models.Publishing.Scopes.by_team p1.team_slug;
        Starter_app.Models.Publishing.Scopes.by_author u1.id dialect;
        Starter_app.Models.Publishing.Scopes.published_only;
      ]
    |> Camavel_db.Query.Scope.and_
         Starter_app.Models.Publishing.Scopes.newest_first
  in
  let filtered =
    Starter_app.Models.Publishing.list_posts_offset ~scope ~page:1 ~per_page:10
      pool
  in
  Alcotest.(check int) "1 published post by u1" 1 filtered.total_count;

  let missing_id =
    must_ok
      (Starter_shared.Ids.Post_id.of_string
         "99999999-0000-4000-8000-000000000999")
  in
  let missing_res =
    Starter_app.Models.Publishing.find_post_or_fail pool missing_id
  in
  Alcotest.(check bool)
    "find_post_or_fail returns Not_found" true
    (match missing_res with Error (`Not_found _) -> true | _ -> false);

  let jid =
    must_ok
      (match
         Camavel_db.Tx.transaction pool (fun tx ->
             Ok
               (Camavel_db.Jobs.enqueue tx
                  Starter_app.Jobs.Notify_post_published.spec
                  {
                    post_id = updated.id;
                    author_id = updated.author_id;
                    version = updated.version;
                  }))
       with
      | Ok id -> Ok id
      | Error () -> Error "enqueue failed")
  in
  Alcotest.(check bool) "enqueued job id > 0" true (jid > 0L)

let test_harness_cleanup () =
  let mdir = migrations_dir () in
  (* 1. SQLite temporary file + -wal + -shm unlinked after with_sqlite_pool *)
  let captured_sqlite_path = ref "" in
  Camavel_test.Db_harness.with_sqlite_pool ~migrations_dir:mdir (fun pool uri ->
      captured_sqlite_path := Camavel_db.Pool.Admin.sqlite_file_path_of_uri uri;
      ignore (Starter_test_support.Factories.User_factory.create pool);
      Alcotest.(check bool)
        "sqlite file exists during test" true
        (Sys.file_exists !captured_sqlite_path));
  Alcotest.(check bool)
    "sqlite file removed on teardown" false
    (Sys.file_exists !captured_sqlite_path);
  Alcotest.(check bool)
    "sqlite -wal removed on teardown" false
    (Sys.file_exists (!captured_sqlite_path ^ "-wal"));
  Alcotest.(check bool)
    "sqlite -shm removed on teardown" false
    (Sys.file_exists (!captured_sqlite_path ^ "-shm"));

  (* 2. Disposable PostgreSQL schema dropped cleanly on teardown *)
  let admin_url =
    Option.value
      (Sys.getenv_opt "CAMAVEL_TEST_PG_URL")
      ~default:"postgresql://postgres:postgres@127.0.0.1:5432/postgres"
  in
  let captured_schema = ref "" in
  Camavel_test.Db_harness.with_postgres_pool ~admin_url ~migrations_dir:mdir
    (fun pool uri ->
      (match Uri.get_query_param uri "options" with
      | Some opts -> (
          match String.split_on_char '=' opts with
          | [ _; schema ] -> captured_schema := String.trim schema
          | _ -> Alcotest.fail ("Unexpected options param: " ^ opts))
      | None -> Alcotest.fail "Missing options query param on disposable PG URI");
      ignore (Starter_test_support.Factories.User_factory.create pool));
  let check_sql =
    Printf.sprintf
      "SELECT count(*)::int FROM information_schema.schemata WHERE schema_name \
       = '%s'"
      !captured_schema
  in
  match Camavel_db.Pool.Admin.pg_query_int ~conninfo:admin_url check_sql with
  | Ok cnt -> Alcotest.(check int) "disposable schema dropped" 0 cnt
  | Error msg -> Alcotest.fail ("Schema existence check error: " ^ msg)

let () =
  let mdir = migrations_dir () in
  Alcotest.run "starter_db"
    [
      ( "models_seeder_factories",
        Camavel_test.Db_harness.dual_dialect_cases ~migrations_dir:mdir
          "Accounts, Publishing, Database_seeder, and Factories"
          test_models_seeder_and_factories );
      ( "harness_cleanup",
        [
          Alcotest.test_case
            "SQLite WAL files unlinked and disposable PG schema dropped" `Quick
            test_harness_cleanup;
        ] );
    ]
