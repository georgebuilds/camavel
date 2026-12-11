(* MIT License. Dual-dialect storage tests for camavel_sanctum.Store. *)

open Camavel_test

let ptime_of_float f =
  match Ptime.of_float_s f with Some t -> t | None -> assert false

let add_days t days =
  match Ptime.add_span t (Ptime.Span.of_int_s (days * 86_400)) with
  | Some t -> t
  | None -> t

let add_seconds t seconds =
  match Ptime.add_span t (Ptime.Span.of_int_s seconds) with
  | Some t -> t
  | None -> t

let now = ptime_of_float 1_800_000_000.0
let user_id_s = "0194e7c2-5b1a-7c3e-9d40-6f2a8b1c4e90"

let user_id =
  match Camavel_shared.Ids.User_id.of_string user_id_s with
  | Ok id -> id
  | Error _ -> assert false

let migrations_dir =
  let dir =
    Filename.concat (Filename.get_temp_dir_name ()) "camavel-sanctum-migrations"
  in
  if not (Sys.file_exists dir) then Unix.mkdir dir 0o700;
  let write name contents =
    let path = Filename.concat dir name in
    let oc = open_out path in
    output_string oc contents;
    close_out oc
  in
  write "0000_create_users.sql"
    "CREATE TABLE users (\n\
    \  id UUID PRIMARY KEY,\n\
    \  email TEXT NOT NULL UNIQUE,\n\
    \  password_hash TEXT NOT NULL,\n\
    \  email_verified_at TIMESTAMPTZ,\n\
    \  created_at TIMESTAMPTZ NOT NULL DEFAULT now()\n\
     );\n";
  write "0000_create_users.sqlite.sql"
    "CREATE TABLE users (\n\
    \  id TEXT PRIMARY KEY,\n\
    \  email TEXT NOT NULL UNIQUE,\n\
    \  password_hash TEXT NOT NULL,\n\
    \  email_verified_at TEXT,\n\
    \  created_at TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))\n\
     );\n";
  write "0001_create_personal_access_tokens.sql"
    Camavel_sanctum.Store.Migration.postgres_sql;
  write "0001_create_personal_access_tokens.sqlite.sql"
    Camavel_sanctum.Store.Migration.sqlite_sql;
  dir

let exec_sql pool sql =
  Camavel_db.Pool.with_connection pool (fun conn ->
      match Camavel_db.Pool.Internal.exec_oneshot conn sql with
      | Ok () -> ()
      | Error err ->
          Alcotest.failf "SQL failed: %s (%s)" sql (Caqti_error.show err))

let insert_user pool =
  exec_sql pool
    (Printf.sprintf
       "INSERT INTO users (id, email, password_hash) VALUES ('%s', \
        'token-test@example.test', 'x')"
       user_id_s)

let delete_user pool =
  exec_sql pool (Printf.sprintf "DELETE FROM users WHERE id = '%s'" user_id_s)

let tx pool f =
  match Camavel_db.Tx.transaction pool (fun tx -> Ok (f tx)) with
  | Ok value -> value
  | Error () -> Alcotest.fail "transaction failed"

let id_counter = ref 0

let next_id () =
  incr id_counter;
  Printf.sprintf "0194e7c2-5b1a-7c3e-9d40-%012x" !id_counter

let next_lookup () =
  incr id_counter;
  Printf.sprintf "%012d" !id_counter

let next_hash () =
  incr id_counter;
  Printf.sprintf "%064x" !id_counter

let insert_token ?id ?lookup_id ?token_hash ?(abilities = [ "posts:read" ])
    ?(origin = Camavel_sanctum.Store.Settings) ?origin_ref ?(created_at = now)
    ?(expires_at = add_days now 30) pool =
  tx pool (fun tx ->
      Camavel_sanctum.Store.insert tx
        ~id:(Option.value ~default:(next_id ()) id)
        ~user_id
        ~name:(Option.value ~default:"nightly-export" (Some "nightly-export"))
        ~lookup_id:(Option.value ~default:(next_lookup ()) lookup_id)
        ~token_hash:(Option.value ~default:(next_hash ()) token_hash)
        ~abilities ~origin ?origin_ref ~created_at ~expires_at ())

let check_token (expected : Camavel_sanctum.Store.token)
    (actual : Camavel_sanctum.Store.token) =
  Alcotest.(check string) "lookup id" expected.lookup_id actual.lookup_id;
  Alcotest.(check int)
    "abilities"
    (List.length expected.abilities)
    (List.length actual.abilities);
  Alcotest.(check bool)
    "hash" true
    (String.equal expected.token_hash actual.token_hash)

let test_round_trip () =
  Db_harness.dual_dialect_cases ~migrations_dir "store round trip"
    (fun _dialect pool ->
      insert_user pool;
      let token = insert_token ~origin_ref:"siwe:0xabc" pool in
      (match Camavel_sanctum.Store.find_by_lookup_id pool token.lookup_id with
      | Some found -> check_token token found
      | None -> Alcotest.fail "lookup by handle did not find the token");
      (match Camavel_sanctum.Store.find_by_id pool token.id with
      | Some found -> check_token token found
      | None -> Alcotest.fail "lookup by id did not find the token");
      Alcotest.(check int)
        "one token" 1
        (List.length (Camavel_sanctum.Store.list_for_user pool user_id));
      Alcotest.(check int)
        "one active" 1
        (Camavel_sanctum.Store.active_count pool ~now user_id))

let test_touch_and_revoke () =
  Db_harness.dual_dialect_cases ~migrations_dir "store touch and revoke"
    (fun _dialect pool ->
      insert_user pool;
      let token = insert_token pool in
      let touched =
        tx pool (fun tx ->
            Camavel_sanctum.Store.touch_last_used tx ~now ~window_s:300
              ~id:token.id ~ip:"203.0.113.7" ~user_agent:"test-agent" ())
      in
      Alcotest.(check bool) "first touch writes" true touched;
      let touched_again =
        tx pool (fun tx ->
            Camavel_sanctum.Store.touch_last_used tx ~now:(add_seconds now 60)
              ~window_s:300 ~id:token.id ())
      in
      Alcotest.(check bool) "recent touch is skipped" false touched_again;
      let touched_later =
        tx pool (fun tx ->
            Camavel_sanctum.Store.touch_last_used tx ~now:(add_seconds now 301)
              ~window_s:300 ~id:token.id ())
      in
      Alcotest.(check bool) "stale touch writes" true touched_later;
      let revoked =
        tx pool (fun tx ->
            Camavel_sanctum.Store.revoke tx ~now ~id:token.id
              ~reason:Camavel_sanctum.Store.Owner)
      in
      Alcotest.(check bool) "revoked" true revoked;
      let revoked_again =
        tx pool (fun tx ->
            Camavel_sanctum.Store.revoke tx ~now ~id:token.id
              ~reason:Camavel_sanctum.Store.Owner)
      in
      Alcotest.(check bool) "second revoke is a no-op" false revoked_again;
      (match Camavel_sanctum.Store.find_by_id pool token.id with
      | Some found ->
          Alcotest.(check bool)
            "revoked_at set" true
            (Option.is_some found.revoked_at);
          Alcotest.(check bool)
            "reason recorded" true
            (found.revoked_reason = Some Camavel_sanctum.Store.Owner)
      | None -> Alcotest.fail "token disappeared");
      Alcotest.(check int)
        "no active tokens" 0
        (Camavel_sanctum.Store.active_count pool ~now user_id))

let test_revoke_by_origin_ref () =
  Db_harness.dual_dialect_cases ~migrations_dir "store revoke by origin"
    (fun _dialect pool ->
      insert_user pool;
      let first = insert_token ~origin_ref:"siwe:0xabc" pool in
      let second = insert_token ~origin_ref:"siwe:0xabc" pool in
      let other = insert_token ~origin_ref:"siwe:0xdef" pool in
      let count =
        tx pool (fun tx ->
            Camavel_sanctum.Store.revoke_by_origin_ref tx ~now ~user_id
              ~origin_ref:"siwe:0xabc")
      in
      Alcotest.(check int) "two revoked" 2 count;
      (match Camavel_sanctum.Store.find_by_id pool first.id with
      | Some token ->
          Alcotest.(check bool)
            "first revoked" true
            (Option.is_some token.revoked_at)
      | None -> Alcotest.fail "first token disappeared");
      (match Camavel_sanctum.Store.find_by_id pool second.id with
      | Some token ->
          Alcotest.(check bool)
            "second revoked" true
            (Option.is_some token.revoked_at)
      | None -> Alcotest.fail "second token disappeared");
      match Camavel_sanctum.Store.find_by_id pool other.id with
      | Some token ->
          Alcotest.(check bool)
            "other origin survives" true
            (Option.is_none token.revoked_at)
      | None -> Alcotest.fail "other token disappeared")

let test_constraints_and_cascade () =
  Db_harness.dual_dialect_cases ~migrations_dir "store constraints and cascade"
    (fun _dialect pool ->
      insert_user pool;
      let expect_failure label f =
        match f () with
        | _ -> Alcotest.failf "%s unexpectedly succeeded" label
        | exception _ -> ()
      in
      expect_failure "short hash" (fun () ->
          insert_token ~token_hash:(String.make 10 'a') pool);
      expect_failure "expiry not after creation" (fun () ->
          insert_token ~created_at:now ~expires_at:now pool);
      let token = insert_token pool in
      expect_failure "revoked_at without reason" (fun () ->
          exec_sql pool
            (Printf.sprintf
               "UPDATE personal_access_tokens SET revoked_at = \
                '2030-01-01T00:00:00.000000Z' WHERE id = '%s'"
               token.id));
      let () =
        tx pool (fun tx ->
            Camavel_sanctum.Store.insert_event tx ~token_id:token.id ~user_id
              ~lookup_id:token.lookup_id ~event:Camavel_sanctum.Store.Created
              ~actor:"user:test"
              ~detail:(`Assoc [ ("abilities", `List [ `String "posts:read" ]) ])
              ~occurred_at:now ())
        |> ignore
      in
      delete_user pool;
      Alcotest.(check bool)
        "token cascaded" true
        (Option.is_none (Camavel_sanctum.Store.find_by_id pool token.id));
      let events =
        Camavel_sanctum.Store.list_events_for_token pool ~token_id:token.id
          ~limit:10
      in
      Alcotest.(check int) "event survives" 1 (List.length events);
      match events with
      | [ event ] ->
          Alcotest.(check bool)
            "event user nulled" true
            (Option.is_none event.user_id)
      | _ -> Alcotest.fail "expected one event")

let test_prune_and_events () =
  Db_harness.dual_dialect_cases ~migrations_dir "store prune"
    (fun _dialect pool ->
      insert_user pool;
      let expired =
        insert_token ~created_at:(add_days now (-10))
          ~expires_at:(add_days now (-5)) pool
      in
      let revoked = insert_token pool in
      let cutoff = add_days now (-1) in
      let boundary_expiry =
        insert_token ~created_at:(add_days now (-10)) ~expires_at:cutoff pool
      in
      let boundary_revocation = insert_token pool in
      let old_event, boundary_event =
        tx pool (fun tx ->
            let open Camavel_sanctum.Store in
            ignore
              (revoke tx ~now:(add_days now (-5)) ~id:revoked.id
                 ~reason:Operator);
            ignore
              (revoke tx ~now:cutoff ~id:boundary_revocation.id ~reason:Operator);
            let event occurred_at =
              insert_event tx ~token_id:expired.id ~lookup_id:expired.lookup_id
                ~user_id ~event:Created ~actor:"cli:tester" ~occurred_at ()
            in
            let old = event (add_days now (-40)) in
            (old, event (add_days now (-30))))
      in
      let run ~dry_run expected_tokens expected_events =
        match
          Camavel_sanctum.Prune.run ~pool ~now ~retention_days:1
            ~event_retention_days:30 ~dry_run ()
        with
        | Error _ -> Alcotest.fail "expected prune report"
        | Ok report ->
            Alcotest.(check int) "prunable tokens" expected_tokens report.tokens;
            Alcotest.(check int) "prunable events" expected_events report.events
      in
      let check_exists expected (token : Camavel_sanctum.Store.token) =
        Alcotest.(check bool)
          "token exists" expected
          (Option.is_some
             (Camavel_sanctum.Store.find_by_id pool
                token.Camavel_sanctum.Store.id))
      in
      let check_events expected =
        let events =
          Camavel_sanctum.Store.list_events_for_token pool ~token_id:expired.id
            ~limit:10
        in
        Alcotest.(check (list int64))
          "events retained" expected
          (List.map
             (fun (event : Camavel_sanctum.Store.event) -> event.id)
             events)
      in
      run ~dry_run:true 2 1;
      List.iter (check_exists true)
        [ expired; revoked; boundary_expiry; boundary_revocation ];
      check_events [ boundary_event; old_event ];
      run ~dry_run:false 2 1;
      List.iter (check_exists false) [ expired; revoked ];
      List.iter (check_exists true) [ boundary_expiry; boundary_revocation ];
      check_events [ boundary_event ];
      run ~dry_run:false 0 0)

let test_events () =
  Db_harness.dual_dialect_cases ~migrations_dir "store events"
    (fun _dialect pool ->
      insert_user pool;
      let token = insert_token pool in
      let _ =
        tx pool (fun tx ->
            Camavel_sanctum.Store.insert_event tx ~token_id:token.id ~user_id
              ~lookup_id:token.lookup_id ~event:Camavel_sanctum.Store.Created
              ~actor:"user:test"
              ~detail:(`Assoc [ ("origin", `String "settings") ])
              ~ip:"203.0.113.7" ~occurred_at:now ())
      in
      let events =
        Camavel_sanctum.Store.list_events_for_token pool ~token_id:token.id
          ~limit:10
      in
      match events with
      | [ event ] ->
          Alcotest.(check bool)
            "kind" true
            (event.event = Camavel_sanctum.Store.Created);
          Alcotest.(check string) "actor" "user:test" event.actor;
          Alcotest.(check bool)
            "detail" true
            (event.detail = `Assoc [ ("origin", `String "settings") ]);
          Alcotest.(check bool) "ip" true (event.ip = Some "203.0.113.7")
      | _ -> Alcotest.fail "expected one event")

let test_query_count () =
  Db_harness.dual_dialect_cases ~migrations_dir "store query count"
    (fun _dialect pool ->
      insert_user pool;
      let token = insert_token pool in
      let count, summary =
        Camavel_test.Query_counter.with_counter (fun () ->
            Camavel_sanctum.Store.active_count pool ~now user_id)
      in
      Alcotest.(check int) "active count value" 1 count;
      Alcotest.(check int) "active count uses one query" 1 summary.total_count;
      Alcotest.(check string)
        "query name" "sanctum.active_count" (List.hd summary.queries).query_name;
      Alcotest.(check bool)
        "lookup by handle also uses one query" true
        (let _, summary =
           Camavel_test.Query_counter.with_counter (fun () ->
               Camavel_sanctum.Store.find_by_lookup_id pool token.lookup_id)
         in
         summary.total_count = 1))

let explain_req_pg =
  Camavel_db.Query_registry.register ~dialects:`Postgres_only
    ~name:"Camavel_sanctum.Test.explain_pg"
    ~module_path:"packages/camavel_sanctum/test/test_store.ml"
    Caqti_request.Infix.(
      (Caqti_type.unit ->* Caqti_type.string)
      @@ "EXPLAIN SELECT id FROM personal_access_tokens WHERE user_id = \
          '0194e7c2-5b1a-7c3e-9d40-6f2a8b1c4e90'::uuid AND revoked_at IS NULL \
          AND expires_at > '2030-01-01T00:00:00Z'::timestamptz")

let explain_req_sqlite =
  Camavel_db.Query_registry.register ~dialects:`Sqlite_only
    ~name:"Camavel_sanctum.Test.explain_sqlite"
    ~module_path:"packages/camavel_sanctum/test/test_store.ml"
    Caqti_request.Infix.(
      (Caqti_type.unit ->* Caqti_type.(t4 int int int string))
      @@ "EXPLAIN QUERY PLAN SELECT id FROM personal_access_tokens WHERE \
          user_id = '0194e7c2-5b1a-7c3e-9d40-6f2a8b1c4e90' AND revoked_at IS \
          NULL AND expires_at > '2030-01-01T00:00:00Z'")

let test_index_use () =
  Db_harness.dual_dialect_cases ~migrations_dir "store index use"
    (fun dialect pool ->
      insert_user pool;
      match dialect with
      | Camavel_db.Dialect.Sqlite ->
          let rows =
            Camavel_db.Query.On_pool.collect_list ~name:"sanctum.explain" pool
              explain_req_sqlite ()
          in
          let details =
            List.map (fun (_, _, _, detail) -> detail) rows |> String.concat " "
          in
          Alcotest.(check bool)
            "sqlite uses an index" true
            (let lower = String.lowercase_ascii details in
             let needle = "using index" in
             let n = String.length needle in
             let rec loop i =
               i + n <= String.length lower
               && (String.sub lower i n = needle || loop (i + 1))
             in
             loop 0)
      | Camavel_db.Dialect.Postgres ->
          exec_sql pool "SET enable_seqscan = off";
          let rows =
            Camavel_db.Query.On_pool.collect_list ~name:"sanctum.explain" pool
              explain_req_pg ()
          in
          let lower = String.concat " " rows |> String.lowercase_ascii in
          Alcotest.(check bool)
            "postgres uses an index" true
            (let has needle =
               let n = String.length needle in
               let rec loop i =
                 i + n <= String.length lower
                 && (String.sub lower i n = needle || loop (i + 1))
               in
               loop 0
             in
             has "index scan" || has "index only scan"))

let () =
  Alcotest.run "camavel_sanctum store"
    [
      ( "store",
        test_round_trip () @ test_touch_and_revoke ()
        @ test_revoke_by_origin_ref ()
        @ test_constraints_and_cascade ()
        @ test_prune_and_events () @ test_events () @ test_query_count ()
        @ test_index_use () );
    ]
