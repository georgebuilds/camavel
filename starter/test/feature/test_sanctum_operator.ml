(* MIT License. Installed CLI and bearer authentication integration tests. *)

module Http = Camavel_http
module Client = Camavel_test.Test_client
module Harness = Camavel_test.Harness
module Db_harness = Camavel_test.Db_harness

let migrations_dir () =
  let candidates =
    [
      "starter/database/migrations";
      "../../database/migrations";
      "../database/migrations";
    ]
  in
  match List.find_opt Sys.file_exists candidates with
  | Some dir -> dir
  | None -> failwith "Could not locate starter/database/migrations"

let read_all channel =
  let buffer = Buffer.create 1024 in
  (try
     while true do
       Buffer.add_string buffer (input_line channel);
       Buffer.add_char buffer '\n'
     done
   with End_of_file -> ());
  Buffer.contents buffer

let run_cli ~database_url args =
  let bin = Sys.argv.(1) in
  let argv = Array.of_list (bin :: args) in
  let overrides =
    [
      ("DATABASE_URL", database_url);
      ("APP_ENV", "test");
      ("USER", "sanctum-e2e");
    ]
  in
  let keys = List.map fst overrides in
  let base_env =
    Unix.environment () |> Array.to_list
    |> List.filter (fun entry ->
        match String.index_opt entry '=' with
        | None -> true
        | Some index ->
            let key = String.sub entry 0 index in
            (not (List.mem key keys))
            && (not (String.equal key "CAMAVEL_LISTEN_FD"))
            && not (String.equal key "CAMAVEL_READY_FD"))
  in
  let env =
    Array.of_list (base_env @ List.map (fun (k, v) -> k ^ "=" ^ v) overrides)
  in
  let out_channel, in_channel, err_channel =
    Unix.open_process_args_full bin argv env
  in
  close_out in_channel;
  let stdout = read_all out_channel in
  let stderr = read_all err_channel in
  let code =
    match Unix.close_process_full (out_channel, in_channel, err_channel) with
    | Unix.WEXITED code -> code
    | Unix.WSIGNALED signal -> 128 + signal
    | Unix.WSTOPPED signal -> 128 + signal
  in
  (code, String.trim stdout, String.trim stderr)

let parse_stdout output =
  match Yojson.Safe.from_string output with
  | json -> json
  | exception Yojson.Json_error _ -> Alcotest.fail "CLI stdout was not JSON"

let json_member json key = Yojson.Safe.Util.member key json
let json_string json key = json_member json key |> Yojson.Safe.Util.to_string
let json_bool json key = json_member json key |> Yojson.Safe.Util.to_bool

let contains ~haystack ~needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec loop index =
    if nlen = 0 then true
    else if index + nlen > hlen then false
    else if String.sub haystack index nlen = needle then true
    else loop (index + 1)
  in
  loop 0

let count_rows pool =
  let request =
    Caqti_request.Infix.(
      (Caqti_type.unit ->! Caqti_type.int64)
      @@ "SELECT COUNT(*) FROM personal_access_tokens")
  in
  Int64.to_int
    (Camavel_db.Query.On_pool.find ~name:"test.sanctum.count_tokens" pool
       request ())

let make_env ~sw ~stdenv ~pool () =
  let config =
    Camavel.Config.make_test ~asset_version:"test-v1"
      ~session_driver:Http.Session_store.Database ()
  in
  let executor_pool =
    Eio.Executor_pool.create ~sw ~domain_count:1 stdenv#domain_mgr
  in
  let sessions = Http.Session_store.database ~pool () in
  Camavel.Env.make ~config
    ~clock:(stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t)
    ~fs:stdenv#fs
    ~net:(stdenv#net :> [ `Generic ] Eio.Net.ty Eio.Resource.t)
    ~executor_pool ~db:pool ~sessions ()

let make_handler env =
  Starter_app.Application.make_handler
    ~inertia_assets:(Camavel_inertia.Vite.test_stub ~asset_version:"test-v1" ())
    ~password_cost:Camavel_test.Auth_harness.fast_password_cost env

let run_e2e ~sw ~stdenv ~pool ~database_url =
  Starter_test_support.Factories.reset_sequences ();
  let user =
    Starter_test_support.Factories.User_factory.create ~verified:true
      ~email:"operator-e2e@example.test" pool
  in
  ignore
    (Starter_test_support.Factories.Post_factory.create ~author_id:user.id
       ~slug:"sanctum-e2e" ~title:"Sanctum end to end" ~status:`Draft
       ~body:"End to end body." pool);
  let env = make_env ~sw ~stdenv ~pool () in
  let handler = make_handler env in
  let client = Client.make ~sw handler in

  let create_code, create_out, create_err =
    run_cli ~database_url
      [
        "token:create";
        "--user";
        user.email;
        "--name";
        "end to end";
        "--ability";
        "posts:read";
        "--json";
      ]
  in
  Alcotest.(check int) "token:create exit 0" 0 create_code;
  let created = parse_stdout create_out in
  Alcotest.(check bool) "token:create ok" true (json_bool created "ok");
  let data = json_member created "data" in
  let plain = json_string data "token" in
  let lookup_id = json_string data "lookupId" in
  Alcotest.(check bool)
    "secret is a Camavel token" true
    (String.starts_with ~prefix:"cmv_pat_" plain);
  Alcotest.(check int) "lookup id length" 12 (String.length lookup_id);
  Alcotest.(check bool)
    "notice names the handle" true
    (contains ~haystack:create_err ~needle:lookup_id);
  Alcotest.(check bool)
    "notice does not contain the secret" false
    (contains ~haystack:create_err ~needle:plain);
  Alcotest.(check int) "one stored token row" 1 (count_rows pool);

  let digest =
    match Camavel_sanctum.Token.parse plain with
    | Ok token -> Camavel_sanctum.Token.hash token
    | Error _ -> Alcotest.fail "CLI creation returned an invalid token"
  in
  let check_redacted stdout stderr =
    List.iter
      (fun output ->
        Alcotest.(check bool)
          "output excludes secret" false
          (contains ~haystack:output ~needle:plain);
        Alcotest.(check bool)
          "output excludes digest" false
          (contains ~haystack:output ~needle:digest))
      [ stdout; stderr ]
  in
  let read_command args =
    let code, stdout, stderr = run_cli ~database_url args in
    check_redacted stdout stderr;
    Alcotest.(check int) "read command exits successfully" 0 code;
    Alcotest.(check string) "read command stderr" "" stderr;
    stdout
  in
  let read_json command args =
    let result =
      read_command ((command :: args) @ [ "--json" ]) |> parse_stdout
    in
    Alcotest.(check bool) "read command ok" true (json_bool result "ok");
    Alcotest.(check string)
      "command in envelope" command
      (json_string result "command");
    Alcotest.(check int)
      "schemaVersion" 1
      (json_member result "schemaVersion" |> Yojson.Safe.Util.to_int);
    json_member result "data"
  in
  let list args =
    let data = read_json "token:list" args in
    let tokens = json_member data "tokens" |> Yojson.Safe.Util.to_list in
    Alcotest.(check int)
      "count agrees with tokens" (List.length tokens)
      (json_member data "count" |> Yojson.Safe.Util.to_int);
    tokens
  in
  let check_token expected_state row =
    Alcotest.(check string) "lookup id" lookup_id (json_string row "lookupId");
    Alcotest.(check string)
      "owner email" user.email
      (json_string row "ownerEmail");
    Alcotest.(check string)
      "token state" expected_state (json_string row "state")
  in
  let check_list expected_state args =
    match list args with
    | [ row ] -> check_token expected_state row
    | _ -> Alcotest.fail "expected one listed token"
  in
  let check_show expected_state expected_events =
    let data = read_json "token:show" [ lookup_id ] in
    check_token expected_state (json_member data "token");
    let events = json_member data "events" |> Yojson.Safe.Util.to_list in
    Alcotest.(check (list string))
      "audit event kinds" expected_events
      (List.map (fun event -> json_string event "event") events
      |> List.sort String.compare)
  in
  check_list "active" [];
  check_list "active" [ "--user"; user.email ];
  let other =
    Starter_test_support.Factories.User_factory.create ~verified:true
      ~email:"other-operator@example.test" pool
  in
  Alcotest.(check int)
    "other owner has no tokens" 0
    (List.length (list [ "--user"; other.email ]));
  check_show "active" [ "created" ];
  let human_list = read_command [ "token:list" ] in
  Alcotest.(check bool)
    "human list includes lookup, owner, and state" true
    (List.for_all
       (fun needle -> contains ~haystack:human_list ~needle)
       [ lookup_id; user.email; "active" ]);
  let human_show = read_command [ "token:show"; lookup_id ] in
  Alcotest.(check bool)
    "human show includes ability and creation event" true
    (List.for_all
       (fun needle -> contains ~haystack:human_show ~needle)
       [ "posts:read"; "event=created" ]);
  List.iter
    (fun (status, error_code, args) ->
      let code, stdout, stderr = run_cli ~database_url (args @ [ "--json" ]) in
      check_redacted stdout stderr;
      Alcotest.(check int) "invalid read command exit status" status code;
      let errors =
        json_member (parse_stdout stdout) "errors" |> Yojson.Safe.Util.to_list
      in
      match errors with
      | [ error ] ->
          Alcotest.(check string)
            "error code" error_code (json_string error "code")
      | _ -> Alcotest.fail "expected one read error")
    [
      (2, "invalid_argument", [ "token:show"; plain ]);
      (2, "invalid_argument", [ "token:show"; lookup_id; plain ]);
      (1, "token_not_found", [ "token:show"; "000000000000" ]);
      (1, "user_not_found", [ "token:list"; "--user"; plain ]);
      (3, "invalid_database_url", [ "token:list"; "--database-url"; plain ]);
    ];

  let authorized =
    Client.get client
      ~headers:[ ("Authorization", "Bearer " ^ plain) ]
      "/api/posts"
  in
  Client.assert_status 200 authorized;
  Alcotest.(check bool)
    "token owner's post is visible" true
    (contains ~haystack:authorized.body ~needle:"Sanctum end to end");
  Alcotest.(check int)
    "bearer response has no Set-Cookie" 0
    (List.length
       (List.filter
          (fun (name, _) ->
            String.equal (String.lowercase_ascii name) "set-cookie")
          authorized.headers));

  let revoke_code, revoke_out, revoke_err =
    run_cli ~database_url
      [ "token:revoke"; lookup_id; "--reason"; plain; "--json" ]
  in
  Alcotest.(check int) "token:revoke exit 0" 0 revoke_code;
  Alcotest.(check bool)
    "revoke ok" true
    (json_bool (parse_stdout revoke_out) "ok");
  check_redacted revoke_out revoke_err;
  Alcotest.(check int)
    "default list excludes revoked tokens" 0
    (List.length (list []));
  check_list "revoked" [ "--include-revoked" ];
  check_list "revoked" [ "--include-revoked"; "--user"; user.email ];
  check_show "revoked" [ "created"; "first_used"; "revoked" ];
  let revoked_show = read_command [ "token:show"; lookup_id ] in
  Alcotest.(check bool)
    "human show includes revocation state and event" true
    (List.for_all
       (fun needle -> contains ~haystack:revoked_show ~needle)
       [ "state=revoked"; "event=revoked" ]);
  List.iter
    (fun args ->
      let code, stdout, stderr = run_cli ~database_url args in
      Alcotest.(check bool) "invalid revocation fails" true (code <> 0);
      check_redacted stdout stderr)
    [
      [ "token:revoke"; lookup_id; "--json" ];
      [ "token:revoke"; plain; "--json" ];
      [ "token:revoke"; lookup_id; plain ];
      [ "token:revoke"; lookup_id; "--database-url"; plain; "--json" ];
    ];
  let refused =
    Client.get client
      ~headers:[ ("Authorization", "Bearer " ^ plain) ]
      "/api/posts"
  in
  Client.assert_status 401 refused;
  Alcotest.(check string)
    "revoked token is invalid_token" "invalid_token"
    (json_string (parse_stdout refused.body) "error");

  let code, stdout, stderr =
    run_cli ~database_url
      [
        "token:create";
        "--user";
        user.email;
        "--name";
        digest;
        "--ability";
        "posts:read";
        "--expires-in";
        "1h";
      ]
  in
  Alcotest.(check int) "plain create succeeds" 0 code;
  let token =
    match Camavel_sanctum.Token.parse stdout with
    | Ok token -> token
    | Error _ -> Alcotest.fail "plain stdout must contain exactly one token"
  in
  Alcotest.(check bool)
    "plain creation stderr excludes secret" false
    (contains ~haystack:stderr ~needle:stdout);
  let second_lookup = Camavel_sanctum.Token.lookup_id token in
  let expire =
    Caqti_request.Infix.(
      (Caqti_type.string ->. Caqti_type.unit)
      @@ "UPDATE personal_access_tokens SET created_at = \
          '2000-01-01T00:00:00Z', expires_at = '2000-01-02T00:00:00Z' WHERE \
          lookup_id = ?")
  in
  Camavel_db.Query.On_pool.exec ~name:"test.sanctum.expire_token" pool expire
    second_lookup;
  (match list [] with
  | [ row ] ->
      Alcotest.(check string)
        "expired token remains listed" "expired" (json_string row "state");
      Alcotest.(check string)
        "credential-shaped label is redacted" "<REDACTED>"
        (json_string row "name")
  | _ -> Alcotest.fail "expected one expired token");
  let second_show = read_command [ "token:show"; second_lookup ] in
  Alcotest.(check bool)
    "human show includes expired state and redacted label" true
    (List.for_all
       (fun needle -> contains ~haystack:second_show ~needle)
       [ "state=expired"; "<REDACTED>" ]);
  let code, revoke_stdout, revoke_stderr =
    run_cli ~database_url [ "token:revoke"; second_lookup ]
  in
  Alcotest.(check int) "plain revoke succeeds" 0 code;
  Alcotest.(check bool)
    "plain revocation excludes secret" false
    (contains ~haystack:revoke_stdout ~needle:stdout
    || contains ~haystack:revoke_stderr ~needle:stdout);

  let module Store = Camavel_sanctum.Store in
  let previously_revoked = Store.find_by_lookup_id pool lookup_id in
  let create_for email =
    let code, stdout, _ =
      run_cli ~database_url
        [
          "token:create";
          "--user";
          email;
          "--name";
          "bulk fixture";
          "--ability";
          "posts:read";
          "--json";
        ]
    in
    Alcotest.(check int) "bulk fixture creation" 0 code;
    json_string (json_member (parse_stdout stdout) "data") "lookupId"
  in
  let active_lookup = create_for user.email in
  let expired_lookup = create_for user.email in
  let unrelated_lookup = create_for other.email in
  Camavel_db.Query.On_pool.exec ~name:"test.sanctum.expire_token" pool expire
    expired_lookup;
  let unrelated = Store.find_by_lookup_id pool unrelated_lookup in
  let revoke_user = [ "--user"; user.email; "--reason"; plain ] in
  let bulk = read_json "token:revoke-user" revoke_user in
  let int_field data key = json_member data key |> Yojson.Safe.Util.to_int in
  Alcotest.(check int) "two unrevoked tokens changed" 2 (int_field bulk "count");
  Alcotest.(check (list string))
    "bulk reports only changed public handles"
    (List.sort String.compare [ active_lookup; expired_lookup ])
    (json_member bulk "lookupIds"
    |> Yojson.Safe.Util.to_list
    |> List.map Yojson.Safe.Util.to_string);
  let repeated = read_json "token:revoke-user" revoke_user in
  Alcotest.(check int) "repeat changes no tokens" 0 (int_field repeated "count");
  Alcotest.(check string)
    "human idempotent result" "Revoked 0 token(s)."
    (read_command ("token:revoke-user" :: revoke_user));
  Alcotest.(check bool)
    "previous revocation metadata is preserved" true
    (previously_revoked = Store.find_by_lookup_id pool lookup_id);
  check_show "revoked" [ "created"; "first_used"; "refused_revoked"; "revoked" ];
  Alcotest.(check bool)
    "other account token is unchanged" true
    (unrelated = Store.find_by_lookup_id pool unrelated_lookup);
  let token_id lookup =
    match Store.find_by_lookup_id pool lookup with
    | Some row -> row.id
    | None -> Alcotest.fail "expected a stored token row"
  in
  let expired_id = token_id expired_lookup in
  List.iter
    (fun lookup ->
      let events =
        Store.list_events_for_token pool ~token_id:(token_id lookup) ~limit:10
      in
      match
        List.filter (fun (event : Store.event) -> event.event = Revoked) events
      with
      | [ event ] ->
          Alcotest.(check string)
            "bulk event actor" "cli:sanctum-e2e" event.actor;
          Alcotest.(check bool)
            "bulk event links its owner and token" true
            (event.user_id = Some user.id && event.lookup_id = Some lookup)
      | _ -> Alcotest.fail "expected exactly one bulk revoke event")
    [ active_lookup; expired_lookup ];
  let age_event =
    Caqti_request.Infix.(
      (Caqti_type.string ->. Caqti_type.unit)
      @@ "UPDATE personal_access_token_events SET occurred_at = \
          '2000-01-02T00:00:00.000000Z' WHERE lookup_id = ? AND event = \
          'created'")
  in
  Camavel_db.Query.On_pool.exec ~name:"test.sanctum.age_event" pool age_event
    expired_lookup;
  let prune_flags =
    [ "--retention-days"; "1"; "--event-retention-days"; "2" ]
  in
  let check_prune ~dry_run ~tokens ~events data =
    Alcotest.(check bool) "dry-run marker" dry_run (json_bool data "dryRun");
    Alcotest.(check int) "prunable token count" tokens (int_field data "tokens");
    Alcotest.(check int) "prunable event count" events (int_field data "events");
    Alcotest.(check int)
      "token retention setting" 1
      (int_field data "retentionDays");
    Alcotest.(check int)
      "event retention setting" 2
      (int_field data "eventRetentionDays")
  in
  let dry_args = "--dry-run" :: prune_flags in
  check_prune ~dry_run:true ~tokens:2 ~events:1
    (read_json "token:prune" dry_args);
  Alcotest.(check bool)
    "human dry run reports counts" true
    (String.starts_with ~prefix:"Would prune 2 token row(s) and 1 event row(s)"
       (read_command ("token:prune" :: dry_args)));
  Alcotest.(check int) "dry run left all token rows" 5 (count_rows pool);
  Alcotest.(check int)
    "dry run left old event" 2
    (List.length
       (Store.list_events_for_token pool ~token_id:expired_id ~limit:10));
  check_prune ~dry_run:false ~tokens:2 ~events:1
    (read_json "token:prune" prune_flags);
  check_prune ~dry_run:false ~tokens:0 ~events:0
    (read_json "token:prune" prune_flags);
  Alcotest.(check int) "prune left three recent token rows" 3 (count_rows pool);
  Alcotest.(check bool)
    "other account remains active" true
    (unrelated = Store.find_by_lookup_id pool unrelated_lookup);
  (match Store.list_events_for_token pool ~token_id:expired_id ~limit:10 with
  | [ event ] ->
      Alcotest.(check bool)
        "recent revoke event outlives pruned token" true
        (event.event = Revoked && event.lookup_id = Some expired_lookup)
  | _ -> Alcotest.fail "expected the recent audit event to survive pruning");
  List.iter
    (fun (status, error_code, message, args) ->
      let check args =
        let code, out, err = run_cli ~database_url args in
        check_redacted out err;
        Alcotest.(check int) "failed command exit" status code;
        Alcotest.(check string) "safe stderr diagnostic" message err;
        out
      in
      Alcotest.(check string) "human error has empty stdout" "" (check args);
      let envelope = check (args @ [ "--json" ]) |> parse_stdout in
      match json_member envelope "errors" |> Yojson.Safe.Util.to_list with
      | [ error ] ->
          Alcotest.(check string)
            "structured error code" error_code (json_string error "code")
      | _ -> Alcotest.fail "expected one structured diagnostic")
    [
      ( 1,
        "user_not_found",
        "No user with that email address.",
        [ "token:revoke-user"; "--user"; plain ] );
      ( 2,
        "invalid_argument",
        "retention days must be positive and give a supported cutoff",
        [ "token:prune"; "--retention-days"; "0" ] );
      ( 2,
        "invalid_argument",
        "event retention days must be positive and give a supported cutoff",
        [ "token:prune"; "--event-retention-days"; string_of_int max_int ] );
      ( 2,
        "invalid_argument",
        "Invalid command or arguments. See --help.",
        [ "token:prune"; "--retention-days"; plain ] );
    ]

let run_fixture pool uri =
  Harness.run_eio @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  run_e2e ~sw ~stdenv ~pool ~database_url:(Uri.to_string uri)

let () =
  let migrations_dir = migrations_dir () in
  (* The executable argument belongs to the fixture, not Alcotest. *)
  let argv = [| Sys.argv.(0) |] in
  Alcotest.run ~argv "test_sanctum_operator"
    [
      ( "end_to_end",
        [
          Alcotest.test_case "installed CLI on SQLite 3" `Quick (fun () ->
              Db_harness.with_sqlite_pool ~migrations_dir run_fixture);
          Alcotest.test_case "installed CLI on PostgreSQL 16" `Quick (fun () ->
              Db_harness.skip_unless_postgres ();
              Db_harness.with_postgres_pool ~migrations_dir
                ~isolation:Db_harness.Disposable_database run_fixture);
        ] );
    ]
