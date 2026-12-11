(* MIT License. End-to-end operator test: create a token with the CLI, call
   /api/posts with it, revoke it, and observe 401. *)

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
    run_cli ~database_url [ "token:revoke"; lookup_id; "--json" ]
  in
  Alcotest.(check int) "token:revoke exit 0" 0 revoke_code;
  Alcotest.(check bool)
    "revoke ok" true
    (json_bool (parse_stdout revoke_out) "ok");
  let check_redacted stdout stderr =
    Alcotest.(check bool)
      "stdout excludes secret" false
      (contains ~haystack:stdout ~needle:plain);
    Alcotest.(check bool)
      "stderr excludes secret" false
      (contains ~haystack:stderr ~needle:plain)
  in
  check_redacted revoke_out revoke_err;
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
        "plain output";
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
  let code, revoke_stdout, revoke_stderr =
    run_cli ~database_url
      [ "token:revoke"; Camavel_sanctum.Token.lookup_id token ]
  in
  Alcotest.(check int) "plain revoke succeeds" 0 code;
  Alcotest.(check bool)
    "plain revocation excludes secret" false
    (contains ~haystack:revoke_stdout ~needle:stdout
    || contains ~haystack:revoke_stderr ~needle:stdout)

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
