let contains_sub haystack needle =
  let hlen = String.length haystack in
  let nlen = String.length needle in
  if nlen = 0 then true
  else
    let rec loop i =
      if i + nlen > hlen then false
      else if String.sub haystack i nlen = needle then true
      else loop (i + 1)
    in
    loop 0

let test_all_32_canonical_commands_implemented () =
  let reg = Camavel_cli.Cli_runner.default_registry () in
  let grammar = Camavel_cli.Subcommand_registry.canonical_grammar in
  Alcotest.(check int) "32 canonical commands" 32 (List.length grammar);
  List.iter
    (fun name ->
      match Camavel_cli.Subcommand_registry.find reg name with
      | None -> Alcotest.fail ("Missing canonical subcommand: " ^ name)
      | Some entry ->
          Alcotest.(check bool) (name ^ " implemented") true entry.implemented)
    grammar

let test_queue_csv_parser_and_in_process_runner () =
  Alcotest.(check (result (list string) string))
    "trims and deduplicates preserving order"
    (Ok [ "default"; "mail"; "webhooks" ])
    (Camavel_cli.Cmd_queue.parse_queues_csv
       " default, mail , default, webhooks ");
  List.iter
    (fun bad ->
      Alcotest.(check bool)
        ("rejects bad queue csv: " ^ bad)
        true
        (Result.is_error (Camavel_cli.Cmd_queue.parse_queues_csv bad)))
    [ ""; " , "; "UPPER"; "default,-bad"; "bad space" ];
  let captured_args = ref [] in
  let reg = Camavel_cli.Subcommand_registry.create_default () in
  let mock_work =
    Camavel_cli.Cmd_queue.work_entry
      ~in_process_runner:(fun args ->
        captured_args := args;
        (0, `Assoc [ ("claimed", `Int 2); ("succeeded", `Int 2) ], [ "ok" ]))
      ()
  in
  Camavel_cli.Subcommand_registry.register_or_replace reg mock_work;
  let rc =
    Camavel_cli.Cli_runner.run ~registry:reg
      ~argv:
        [|
          "camavel";
          "queue:work";
          "--queues";
          "mail,default,mail";
          "--concurrency";
          "2";
          "--once";
          "--no-listen";
        |]
      ()
  in
  Alcotest.(check int) "mock queue:work exit 0" 0 rc;
  Alcotest.(check bool)
    "forwarded deduplicated queues" true
    (List.mem "mail,default" !captured_args);
  Alcotest.(check bool)
    "forwarded --once" true
    (List.mem "--once" !captured_args);
  Alcotest.(check bool)
    "forwarded --no-listen" true
    (List.mem "--no-listen" !captured_args)

let healthy_mock_runner : Camavel_cli.Cmd_doctor.probe_runner =
  let capture_line prog _args =
    match prog with
    | "ocamlc" -> Some "5.5.2"
    | "dune" -> Some "3.25.0"
    | "ocamlformat" -> Some "0.30.0"
    | "ocamllsp" -> Some "1.28.1"
    | "utop" -> Some "2.18.0"
    | "node" -> Some "v25.0.0"
    | "npm" -> Some "11.0.0"
    | "sqlite3" -> Some "3.54.1 2026-01-01"
    | "psql" -> Some "psql (PostgreSQL) 16.16"
    | "melc" -> Some "Melange 7.0.1-55 (Using OCaml:5.5.2+Melange)"
    | "ocamlfind" -> Some "/mock/lib/reason-react-ppx"
    | "tsc" -> Some "Version 5.9.3"
    | _ -> None
  in
  {
    which = (fun cmd -> Some ("/usr/bin/" ^ cmd));
    capture_line;
    is_macos = true;
    native_resolution =
      {
        library_dirs = [ "/opt/homebrew/opt/libpq/lib" ];
        pkgconfig_dirs = [ "/opt/homebrew/opt/libpq/lib/pkgconfig" ];
        include_dirs = [ "/opt/homebrew/opt/libpq/include" ];
        bin_dirs = [ "/opt/homebrew/opt/libpq/bin" ];
      };
    stublibs_dir = Some "/mock/stublibs";
    file_exists = (fun _ -> true);
  }

let test_doctor_healthy_and_missing () =
  let code_ok, env_ok, _ =
    Camavel_cli.Cmd_doctor.evaluate ~runner:healthy_mock_runner
      ~require_postgres:false
  in
  Alcotest.(check int) "healthy exit 0" 0 (Camavel_cli.Exit_code.to_int code_ok);
  Alcotest.(check bool) "healthy ok=true" true env_ok.ok;
  Alcotest.(check int) "schemaVersion=1" 1 env_ok.schema_version;

  (* Missing psql without --require-postgres stays warning (exit 0),
     but with --require-postgres exits 1 with remediation *)
  let no_psql_runner =
    {
      healthy_mock_runner with
      capture_line =
        (fun prog args ->
          if prog = "psql" then None
          else healthy_mock_runner.capture_line prog args);
    }
  in
  let code_warn, env_warn, _ =
    Camavel_cli.Cmd_doctor.evaluate ~runner:no_psql_runner
      ~require_postgres:false
  in
  Alcotest.(check int)
    "missing psql optional exit 0" 0
    (Camavel_cli.Exit_code.to_int code_warn);
  Alcotest.(check bool) "missing psql optional ok=true" true env_warn.ok;

  let code_req, env_req, _ =
    Camavel_cli.Cmd_doctor.evaluate ~runner:no_psql_runner
      ~require_postgres:true
  in
  Alcotest.(check int)
    "missing psql required exit 1" 1
    (Camavel_cli.Exit_code.to_int code_req);
  Alcotest.(check bool) "missing psql required ok=false" false env_req.ok;
  Alcotest.(check bool) "has remediation error" true (env_req.errors <> []);

  (* Missing ocamlformat fails required check with exit 1 *)
  let no_fmt_runner =
    {
      healthy_mock_runner with
      capture_line =
        (fun prog args ->
          if prog = "ocamlformat" then None
          else healthy_mock_runner.capture_line prog args);
    }
  in
  let code_fmt, env_fmt, _ =
    Camavel_cli.Cmd_doctor.evaluate ~runner:no_fmt_runner
      ~require_postgres:false
  in
  Alcotest.(check int)
    "missing ocamlformat exit 1" 1
    (Camavel_cli.Exit_code.to_int code_fmt);
  Alcotest.(check bool) "missing ocamlformat ok=false" false env_fmt.ok;
  let rendered = Camavel_cli.Cli_json.to_string_deterministic env_fmt in
  Alcotest.(check bool)
    "remediation mentions ocamlformat 0.30.0" true
    (contains_sub rendered "ocamlformat.0.30.0");

  (* Melange checks: warn when require_melange=false, fail when require_melange=true *)
  let no_melc_runner =
    {
      healthy_mock_runner with
      which =
        (fun cmd -> if cmd = "mlx-pp" then None else Some ("/usr/bin/" ^ cmd));
      capture_line =
        (fun prog args ->
          if prog = "melc" || prog = "ocamlfind" then None
          else healthy_mock_runner.capture_line prog args);
    }
  in
  let code_mel_warn, env_mel_warn, _ =
    Camavel_cli.Cmd_doctor.evaluate_for_project ~require_melange:false
      ~runner:no_melc_runner ~require_postgres:false
  in
  Alcotest.(check int)
    "missing melc optional exit 0" 0
    (Camavel_cli.Exit_code.to_int code_mel_warn);
  Alcotest.(check bool) "missing melc optional ok=true" true env_mel_warn.ok;
  let code_mel_req, env_mel_req, _ =
    Camavel_cli.Cmd_doctor.evaluate_for_project ~require_melange:true
      ~runner:no_melc_runner ~require_postgres:false
  in
  Alcotest.(check int)
    "missing melc required exit 1" 1
    (Camavel_cli.Exit_code.to_int code_mel_req);
  Alcotest.(check bool) "missing melc required ok=false" false env_mel_req.ok;
  let code_mel_ok, env_mel_ok, _ =
    Camavel_cli.Cmd_doctor.evaluate_for_project ~require_melange:true
      ~runner:healthy_mock_runner ~require_postgres:false
  in
  Alcotest.(check int)
    "healthy melange doctor exit 0" 0
    (Camavel_cli.Exit_code.to_int code_mel_ok);
  Alcotest.(check bool) "healthy melange doctor ok=true" true env_mel_ok.ok;

  (* TypeScript compiler check: pass on >= 5.9.0, warn when missing *)
  let find_check_status env id =
    let open Yojson.Safe.Util in
    let checks = member "checks" env.Camavel_cli.Cli_json.data |> to_list in
    let item = List.find (fun c -> member "id" c |> to_string = id) checks in
    (member "status" item |> to_string, member "required" item |> to_bool)
  in
  Alcotest.(check (pair string bool))
    "healthy tsc passes and is non-fatal" ("pass", false)
    (find_check_status env_ok "typescript_compiler");
  let no_tsc_runner =
    {
      healthy_mock_runner with
      capture_line =
        (fun prog args ->
          if prog = "tsc" || Filename.basename prog = "tsc" then None
          else healthy_mock_runner.capture_line prog args);
    }
  in
  let code_no_tsc, env_no_tsc, _ =
    Camavel_cli.Cmd_doctor.evaluate_for_project ~require_melange:false
      ~runner:no_tsc_runner ~require_postgres:false
  in
  Alcotest.(check int)
    "missing tsc stays exit 0" 0
    (Camavel_cli.Exit_code.to_int code_no_tsc);
  Alcotest.(check bool) "missing tsc ok=true" true env_no_tsc.ok;
  Alcotest.(check (pair string bool))
    "missing tsc warns and is non-fatal" ("warn", false)
    (find_check_status env_no_tsc "typescript_compiler")

let test_doctor_version_floors () =
  let with_override prog value =
    {
      healthy_mock_runner with
      capture_line =
        (fun p args ->
          if p = prog then Some value
          else healthy_mock_runner.capture_line p args);
    }
  in
  let assert_check_status ~label ~require_postgres runner check_id want_ok
      want_status =
    let code, env, _ =
      Camavel_cli.Cmd_doctor.evaluate ~runner ~require_postgres
    in
    Alcotest.(check bool) (label ^ " ok") want_ok env.ok;
    Alcotest.(check int)
      (label ^ " exit")
      (if want_ok then 0 else 1)
      (Camavel_cli.Exit_code.to_int code);
    let open Yojson.Safe.Util in
    let checks = member "checks" env.data |> to_list in
    let found =
      List.find (fun item -> member "id" item |> to_string = check_id) checks
    in
    Alcotest.(check string)
      (label ^ " status") want_status
      (member "status" found |> to_string)
  in
  (* SQLite >= 3.35.0 floor *)
  assert_check_status ~label:"sqlite 3.34.9 fails" ~require_postgres:false
    (with_override "sqlite3" "3.34.9 2021-01-01")
    "sqlite3" false "fail";
  assert_check_status ~label:"sqlite 3.35.0 passes" ~require_postgres:false
    (with_override "sqlite3" "3.35.0 2021-03-12")
    "sqlite3" true "pass";
  (* PostgreSQL >= 16.0 floor *)
  assert_check_status ~label:"postgres 15.8 fails when required"
    ~require_postgres:true
    (with_override "psql" "psql (PostgreSQL) 15.8")
    "postgres_client" false "fail";
  assert_check_status ~label:"postgres 16.0 passes when required"
    ~require_postgres:true
    (with_override "psql" "psql (PostgreSQL) 16.0")
    "postgres_client" true "pass";
  (* Node >= 22.0.0 floor *)
  assert_check_status ~label:"node 20.19.0 fails" ~require_postgres:false
    (with_override "node" "v20.19.0")
    "node_and_npm" false "fail";
  assert_check_status ~label:"node 22.0.0 passes" ~require_postgres:false
    (with_override "node" "v22.0.0")
    "node_and_npm" true "pass";
  (* OCaml 5.5.x window *)
  assert_check_status ~label:"ocaml 5.4.0 fails" ~require_postgres:false
    (with_override "ocamlc" "5.4.0")
    "ocaml_compiler" false "fail";
  assert_check_status ~label:"ocaml 5.6.0 fails" ~require_postgres:false
    (with_override "ocamlc" "5.6.0")
    "ocaml_compiler" false "fail";
  assert_check_status ~label:"ocaml 5.5.0 passes" ~require_postgres:false
    (with_override "ocamlc" "5.5.0")
    "ocaml_compiler" true "pass";
  (* Dune 3.25.x window *)
  assert_check_status ~label:"dune 3.24.0 fails" ~require_postgres:false
    (with_override "dune" "3.24.0")
    "dune" false "fail";
  assert_check_status ~label:"dune 3.26.0 fails" ~require_postgres:false
    (with_override "dune" "3.26.0")
    "dune" false "fail";
  assert_check_status ~label:"dune 3.25.1 passes" ~require_postgres:false
    (with_override "dune" "3.25.1")
    "dune" true "pass"

let test_contract_generate_melange_direct () =
  let fixtures_dir =
    let candidates =
      [
        "../../../starter/test/fixtures/contracts";
        "starter/test/fixtures/contracts";
      ]
    in
    match List.find_opt Sys.file_exists candidates with
    | Some d -> d
    | None -> Alcotest.fail "Could not locate starter/test/fixtures/contracts"
  in
  let all_contracts =
    Starter_shared.Posts_contract.all @ Starter_shared.Auth_contract.all
  in
  let code, env, _ =
    Camavel_cli.Cmd_contract_generate.run_in_process_melange_direct
      ~fixtures_dir ~contracts:all_contracts
  in
  Alcotest.(check int)
    "melange_direct exit 0" 0
    (Camavel_cli.Exit_code.to_int code);
  Alcotest.(check bool) "melange_direct ok=true" true env.ok;
  let open Yojson.Safe.Util in
  let data = env.data in
  Alcotest.(check string)
    "status melange_direct" "melange_direct"
    (member "status" data |> to_string);
  Alcotest.(check bool)
    "codegenSkipped true" true
    (member "codegenSkipped" data |> to_bool);
  Alcotest.(check bool)
    "customFixturesVerified >= 1" true
    (member "customFixturesVerified" data |> to_int >= 1)

let test_make_name_validation () =
  Alcotest.(check bool)
    "valid PascalCase" true
    (match Camavel_cli.Cmd_make.validate_module_name "Comments" with
    | Ok ("Comments", "comments") -> true
    | _ -> false);
  Alcotest.(check bool)
    "valid CamelCase" true
    (match Camavel_cli.Cmd_make.validate_module_name "BlogPost" with
    | Ok ("Blog_post", "blog_post") -> true
    | _ -> false);
  List.iter
    (fun bad ->
      match Camavel_cli.Cmd_make.validate_module_name bad with
      | Error (`Path_traversal _) -> ()
      | _ -> Alcotest.fail ("Expected Path_traversal for: " ^ bad))
    [ "../Evil"; "Sub/Controller"; "Sub\\Controller"; "Foo.Bar" ];
  List.iter
    (fun bad ->
      match Camavel_cli.Cmd_make.validate_module_name bad with
      | Error (`Invalid_name _) -> ()
      | _ -> Alcotest.fail ("Expected Invalid_name for: " ^ bad))
    [ ""; "lowercase"; "Match"; "Module"; "Bad-Dash" ]

let test_new_package_slug_validation () =
  Alcotest.(check bool)
    "valid acme-blog" true
    (Camavel_cli.Cmd_new.validate_package_slug "acme-blog" = Ok "acme-blog");
  Alcotest.(check bool)
    "derived from path" true
    (Camavel_cli.Cmd_new.derive_package_slug "/tmp/My_Blog_App/"
    = Ok "my-blog-app");
  List.iter
    (fun bad ->
      match Camavel_cli.Cmd_new.validate_package_slug bad with
      | Error _ -> ()
      | Ok _ -> Alcotest.fail ("Expected invalid slug: " ^ bad))
    [ "camavel"; "camavel-blog"; "match"; "a"; "Bad"; "bad-"; "bad_slug" ]

let test_dev_supervisor_helpers () =
  let excls = Camavel_cli.Dev_supervisor.watch_exclusions in
  Alcotest.(check int) "14 watch exclusions" 14 (List.length excls);
  List.iter
    (fun pat ->
      Alcotest.(check bool) ("exclusion " ^ pat) true (List.mem pat excls))
    [ "^storage"; "/storage"; "^node_modules"; "/node_modules"; "^_opam" ];

  let norm =
    Camavel_cli.Dev_supervisor.normalize_source_path ~dune_root:"/repo"
      "/repo/_build/default/starter/app/http/controllers/posts.ml"
  in
  Alcotest.(check string)
    "normalized workspace-relative path" "starter/app/http/controllers/posts.ml"
    norm;

  let diag : Camavel_cli.Dev_supervisor.Diagnostic.t =
    {
      id = 42;
      severity = Error;
      loc =
        Some
          {
            path = "starter/app/http/controllers/posts.ml";
            start_line = 12;
            start_col = 4;
            stop_line = 12;
            stop_col = 18;
          };
      message = "Type mismatch <script>alert(1)</script>";
      related = [];
    }
  in
  let st =
    Camavel_cli.Dev_supervisor.Build_failed
      { diagnostics = [ diag ]; failed_at_s = 1_700_000_000.0 }
  in
  let html = Camavel_cli.Dev_supervisor.Overlay.render_html st in
  Alcotest.(check bool)
    "HTML escapes script tag" false
    (contains_sub html "<script>alert(1)</script>");
  Alcotest.(check bool)
    "HTML contains SSE endpoint" true
    (contains_sub html "/_dev/events");
  Alcotest.(check bool)
    "HTML contains workspace-relative loc" true
    (contains_sub html "starter/app/http/controllers/posts.ml:12:4");

  let json_s = Camavel_cli.Dev_supervisor.Overlay.render_json st in
  let j = Yojson.Safe.from_string json_s in
  let open Yojson.Safe.Util in
  Alcotest.(check int)
    "overlay schemaVersion" 1
    (j |> member "schemaVersion" |> to_int);
  Alcotest.(check int) "overlay status" 500 (j |> member "status" |> to_int);
  Alcotest.(check string)
    "overlay state" "build_failed"
    (j |> member "state" |> to_string);

  (* Strict bind address resolution never silently widens to 0.0.0.0 *)
  Alcotest.(check (result string string))
    "resolve_bind_addr 127.0.0.2 stays 127.0.0.2" (Ok "127.0.0.2")
    (Camavel_cli.Dev_supervisor.resolve_bind_addr "127.0.0.2"
    |> Result.map Unix.string_of_inet_addr);
  Alcotest.(check (result string string))
    "resolve_bind_addr localhost -> 127.0.0.1" (Ok "127.0.0.1")
    (Camavel_cli.Dev_supervisor.resolve_bind_addr "localhost"
    |> Result.map Unix.string_of_inet_addr);
  Alcotest.(check (result string string))
    "resolve_bind_addr [::1] -> ::1" (Ok "::1")
    (Camavel_cli.Dev_supervisor.resolve_bind_addr "[::1]"
    |> Result.map Unix.string_of_inet_addr);
  Alcotest.(check bool)
    "resolve_bind_addr rejects garbage" true
    (Result.is_error
       (Camavel_cli.Dev_supervisor.resolve_bind_addr "not-a-host-ip"))

let test_skills_snippet_parser () =
  let md_ok =
    "---\n\
     name: sample\n\
     description: Test.\n\
     ---\n\n\
     ```ocaml\n\
     let x = 1\n\
     ```\n\n\
     ```ocaml compile-fail\n\
     let y : int = \"bad\"\n\
     ```\n"
  in
  (match
     Camavel_cli.Cmd_skills.extract_ocaml_snippets ~skill:"sample" md_ok
   with
  | Error _ -> Alcotest.fail "Expected valid snippet extraction"
  | Ok [ s1; s2 ] ->
      Alcotest.(check bool) "s1 normal" false s1.expect_compile_fail;
      Alcotest.(check int) "s1 line" 7 s1.start_line;
      Alcotest.(check bool) "s2 compile-fail" true s2.expect_compile_fail;
      Alcotest.(check int) "s2 line" 11 s2.start_line
  | Ok _ -> Alcotest.fail "Expected exactly 2 snippets");

  let md_doc =
    "# Guide\n\n\
     ```ocaml\n\
     let ignored_illustrative_snippet = not_checked\n\
     ```\n\n\
     ```ocaml check\n\
     let ok_checked = 42\n\
     ```\n\n\
     ```ocaml check compile-fail\n\
     (* expect-error: Type string is not compatible with type Camavel.Secret.t \
     *)\n\
     let (_ : Camavel.Secret.t Camavel_shared.Contract.t) = \
     Camavel_shared.Contract.string\n\
     ```\n"
  in
  (match
     Camavel_cli.Cmd_skills.extract_ocaml_snippets
       ~source:"docs/guide/sample.md" ~require_check_tag:true
       ~skill:"docs/guide/sample.md" md_doc
   with
  | Error _ -> Alcotest.fail "Expected valid doc snippet extraction"
  | Ok [ d1; d2 ] ->
      Alcotest.(check bool) "d1 positive" false d1.expect_compile_fail;
      Alcotest.(check (option string)) "d1 no expect_error" None d1.expect_error;
      Alcotest.(check bool) "d2 compile-fail" true d2.expect_compile_fail;
      Alcotest.(check (option string))
        "d2 expect_error parsed"
        (Some "Type string is not compatible with type Camavel.Secret.t")
        d2.expect_error
  | Ok _ -> Alcotest.fail "Expected exactly 2 checked doc snippets");

  let md_ignore =
    "---\n\
     name: sample\n\
     description: Test.\n\
     ---\n\n\
     ```ocaml ignore\n\
     let x = 1\n\
     ```\n"
  in
  match
    Camavel_cli.Cmd_skills.extract_ocaml_snippets ~skill:"sample" md_ignore
  with
  | Ok _ -> Alcotest.fail "Expected ocaml ignore to be rejected"
  | Error findings ->
      Alcotest.(check bool)
        "disallowed_ignore_tag reported" true
        (List.exists
           (fun (f : Camavel_cli.Cmd_skills.finding) ->
             f.rule = "disallowed_ignore_tag")
           findings)

let test_dev_with_tx_sqlite_and_postgres () =
  let migrations_dir =
    let candidates =
      [ "../../../starter/database/migrations"; "starter/database/migrations" ]
    in
    match List.find_opt Sys.file_exists candidates with
    | Some d -> d
    | None -> Alcotest.fail "Could not locate starter/database/migrations"
  in
  let dev_key =
    "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
  in
  Unix.putenv "APP_KEY" dev_key;
  Unix.putenv "DB_APPLICATION_NAME" "camavel_tinker_unit_test";

  (* 1. SQLite live Starter_app.Dev.with_tx *)
  Camavel_test.Db_harness.with_sqlite_pool ~migrations_dir (fun _pool uri ->
      let db_url = Uri.to_string uri in
      let one =
        Starter_app.Dev.with_tx ~database_url:db_url (fun tx ->
            let req =
              Caqti_request.Infix.(
                (Caqti_type.unit ->! Caqti_type.int) @@ "SELECT 1")
            in
            Camavel_db.Query.find ~name:"tinker.sqlite_ping" tx req ())
      in
      Alcotest.(check int) "sqlite with_tx SELECT 1" 1 one);

  (* 2. PostgreSQL 16 live Starter_app.Dev.with_tx + zero leaked pg_stat_activity sessions *)
  let captured_admin_url = ref "" in
  Camavel_test.Db_harness.with_postgres_pool ~migrations_dir (fun _pool uri ->
      captured_admin_url :=
        Uri.remove_query_param uri "options" |> Uri.to_string;
      let db_url = Uri.to_string uri in
      let two =
        Starter_app.Dev.with_tx ~database_url:db_url (fun tx ->
            let req =
              Caqti_request.Infix.(
                (Caqti_type.unit ->! Caqti_type.int) @@ "SELECT 2")
            in
            Camavel_db.Query.find ~name:"tinker.pg_ping" tx req ())
      in
      Alcotest.(check int) "postgres with_tx SELECT 2" 2 two);
  match
    Camavel_db.Pool.Admin.pg_count_backends ~conninfo:!captured_admin_url
      ~application_name:"camavel_tinker_unit_test"
  with
  | Ok count ->
      Alcotest.(check int) "zero leaked camavel_tinker PG sessions" 0 count
  | Error msg -> Alcotest.fail ("pg_count_backends error: " ^ msg)

let test_make_pluralizer_pascal_and_cli_defaults () =
  (* 1. Pluralizer handles vowel+y, consonant+y, sibilants, and irregulars *)
  let cases =
    [
      ("api_key", "api_keys");
      ("survey", "surveys");
      ("category", "categories");
      ("address", "addresses");
      ("billing_address", "billing_addresses");
      ("box", "boxes");
      ("watch", "watches");
      ("dish", "dishes");
      ("quiz", "quizzes");
      ("status", "statuses");
      ("person", "people");
      ("child", "children");
      ("post", "posts");
      ("posts", "posts");
    ]
  in
  List.iter
    (fun (input, expected) ->
      Alcotest.(check string)
        ("pluralize " ^ input) expected
        (Camavel_cli.Cmd_make.pluralize input))
    cases;

  (* 2. Idiomatic PascalCase TypeScript / Inertia identifiers *)
  Alcotest.(check string)
    "to_ts_pascal blog_post" "BlogPost"
    (Camavel_cli.Cmd_make.to_ts_pascal "blog_post");
  Alcotest.(check string)
    "to_ts_pascal send_welcome_email" "SendWelcomeEmail"
    (Camavel_cli.Cmd_make.to_ts_pascal "send_welcome_email");

  (* 3. Isolated project: make:controller BlogPost & make:model ApiKey --migration & project-root .env *)
  let tmp =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_cli_make_test_%d" (Unix.getpid ()))
  in
  let rec rm_rf path =
    if Sys.file_exists path then
      if Sys.is_directory path then (
        Array.iter (fun n -> rm_rf (Filename.concat path n)) (Sys.readdir path);
        Unix.rmdir path)
      else Unix.unlink path
  in
  let mkdir_p p =
    let rec loop d =
      if d = "" || d = "." || d = "/" || Sys.file_exists d then ()
      else (
        loop (Filename.dirname d);
        Unix.mkdir d 0o755)
    in
    loop p
  in
  let write_file p s =
    mkdir_p (Filename.dirname p);
    let oc = open_out_bin p in
    Fun.protect
      ~finally:(fun () -> close_out_noerr oc)
      (fun () -> output_string oc s)
  in
  rm_rf tmp;
  Fun.protect
    ~finally:(fun () -> try rm_rf tmp with _ -> ())
    (fun () ->
      write_file
        (Filename.concat tmp "dune-project")
        "(lang dune 3.25)\n(name acme_blog)\n";
      write_file
        (Filename.concat tmp "app/dune")
        "(library (name acme_blog_app))\n";
      write_file (Filename.concat tmp "bin/dune") "(executable (name main))\n";
      write_file
        (Filename.concat tmp "shared/dune")
        "(library (name acme_blog_shared))\n";
      write_file
        (Filename.concat tmp ".env")
        "DATABASE_URL=sqlite3:///tmp/acme_from_dotenv.sqlite3\n";
      mkdir_p (Filename.concat tmp "database/migrations");
      mkdir_p (Filename.concat tmp "app/http/controllers");

      (* Project-root .env resolves from nested subdirectory *)
      Alcotest.(check (option string))
        "read_dotenv_var from app/http/controllers finds root .env"
        (Some "sqlite3:///tmp/acme_from_dotenv.sqlite3")
        (Camavel_cli.Project_context.read_dotenv_var
           ~start_dir:(Filename.concat tmp "app/http/controllers")
           ~key:"DATABASE_URL" ());

      (* make:controller BlogPost emits BlogPostIndexProps and BlogPost/Index *)
      let code_c, _env_c, _ =
        Camavel_cli.Cmd_make.run_make ~root_override:tmp
          ~kind:
            (Camavel_cli.Cmd_make.Controller { resource = false; html = false })
          ~raw_name:"BlogPost" ~force:true ~json:true ()
      in
      Alcotest.(check int)
        "make:controller BlogPost exits 0" 0
        (Camavel_cli.Exit_code.to_int code_c);
      let ctrl_ml =
        In_channel.with_open_bin
          (Filename.concat tmp "app/http/controllers/blog_post.ml")
          In_channel.input_all
      in
      Alcotest.(check bool)
        "controller uses BlogPostIndexProps" true
        (contains_sub ctrl_ml "BlogPostIndexProps");
      Alcotest.(check bool)
        "controller uses BlogPost/Index" true
        (contains_sub ctrl_ml "BlogPost/Index");

      (* make:model ApiKey --migration creates create_api_keys migration & api_keys table *)
      let code_m, _env_m, _ =
        Camavel_cli.Cmd_make.run_make ~root_override:tmp
          ~kind:(Camavel_cli.Cmd_make.Model { with_migration = true })
          ~raw_name:"ApiKey" ~force:true ~json:true ()
      in
      Alcotest.(check int)
        "make:model ApiKey --migration exits 0" 0
        (Camavel_cli.Exit_code.to_int code_m);
      let model_ml =
        In_channel.with_open_bin
          (Filename.concat tmp "app/models/api_key.ml")
          In_channel.input_all
      in
      Alcotest.(check bool)
        "model queries FROM api_keys" true
        (contains_sub model_ml "FROM api_keys");
      let mig_files =
        Sys.readdir (Filename.concat tmp "database/migrations") |> Array.to_list
      in
      Alcotest.(check bool)
        "migration filename contains create_api_keys" true
        (List.exists (fun f -> contains_sub f "create_api_keys") mig_files))

let test_react_new_conflict_detect_and_contract_gen () =
  let rec rm_rf path =
    if Sys.file_exists path then
      let st = Unix.lstat path in
      match st.st_kind with
      | Unix.S_DIR ->
          Array.iter
            (fun n -> rm_rf (Filename.concat path n))
            (Sys.readdir path);
          Unix.rmdir path
      | _ -> Unix.unlink path
  in
  let read_file path = In_channel.with_open_bin path In_channel.input_all in
  let tmp =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_cli_react_unit_%d_%d" (Unix.getpid ())
         (Random.int 1_000_000))
  in
  if Sys.file_exists tmp then rm_rf tmp;
  Unix.mkdir tmp 0o755;
  Fun.protect
    ~finally:(fun () -> try rm_rf tmp with _ -> ())
    (fun () ->
      (* 1. Conflicting --react --melange exits 2 with conflicting_frontend_flags *)
      let conflict_dir = Filename.concat tmp "conflict-app" in
      let rc_conflict, env_conflict, _ =
        Camavel_cli.Cmd_new.run_new
          {
            target_dir = conflict_dir;
            package_name = None;
            db = Camavel_cli.Cmd_new.Sqlite;
            melange = true;
            react = true;
            minimal = false;
            framework_path = None;
            force = false;
            json = true;
          }
      in
      Alcotest.(check int)
        "conflicting --react --melange exits 2" 2
        (Camavel_cli.Exit_code.to_int rc_conflict);
      Alcotest.(check bool) "conflict ok=false" false env_conflict.ok;
      Alcotest.(check string)
        "conflict error code" "conflicting_frontend_flags"
        (List.hd env_conflict.errors).code;
      Alcotest.(check bool)
        "conflict did not create target dir" false
        (Sys.file_exists conflict_dir);

      (* 2. camavel new --react scaffolds standalone React_ts project with zero Melange/PPX deps *)
      let react_dir = Filename.concat tmp "acme-react" in
      let rc_react, env_react, _ =
        Camavel_cli.Cmd_new.run_new
          {
            target_dir = react_dir;
            package_name = None;
            db = Camavel_cli.Cmd_new.Sqlite;
            melange = false;
            react = true;
            minimal = false;
            framework_path = None;
            force = false;
            json = true;
          }
      in
      Alcotest.(check int)
        "new --react exits 0" 0
        (Camavel_cli.Exit_code.to_int rc_react);
      Alcotest.(check bool) "new --react ok=true" true env_react.ok;
      Alcotest.(check string)
        "frontend is react-ts" "react-ts"
        Yojson.Safe.Util.(member "frontend" env_react.data |> to_string);
      let dp = read_file (Filename.concat react_dir "dune-project") in
      let opam = read_file (Filename.concat react_dir "acme-react.opam") in
      List.iter
        (fun forbidden ->
          Alcotest.(check bool)
            ("dune-project excludes " ^ forbidden)
            false
            (contains_sub dp forbidden);
          Alcotest.(check bool)
            ("opam excludes " ^ forbidden)
            false
            (contains_sub opam forbidden))
        [
          "melange";
          "mlx";
          "reason-react";
          "camavel_inertia_melange";
          "preprocess";
        ];

      (* 3. Project_context.detect identifies React_ts, Vue_ts, and Melange_react *)
      let ctx_react =
        Result.get_ok
          (Camavel_cli.Project_context.detect ~start_dir:react_dir ())
      in
      Alcotest.(check string)
        "standalone React_ts detected" "react-ts"
        (Camavel_cli.Project_context.frontend_to_string ctx_react.frontend);
      Alcotest.(check (option string))
        "standalone React_ts has no melange watch target" None
        ctx_react.melange_watch_target;

      let vue_dir = Filename.concat tmp "acme-vue" in
      let rc_vue, _, _ =
        Camavel_cli.Cmd_new.run_new
          {
            target_dir = vue_dir;
            package_name = None;
            db = Camavel_cli.Cmd_new.Sqlite;
            melange = false;
            react = false;
            minimal = false;
            framework_path = None;
            force = false;
            json = true;
          }
      in
      Alcotest.(check int)
        "new Vue exits 0" 0
        (Camavel_cli.Exit_code.to_int rc_vue);
      let ctx_vue =
        Result.get_ok (Camavel_cli.Project_context.detect ~start_dir:vue_dir ())
      in
      Alcotest.(check string)
        "standalone Vue_ts detected" "vue-ts"
        (Camavel_cli.Project_context.frontend_to_string ctx_vue.frontend);

      let mel_dir = Filename.concat tmp "acme-melange" in
      let rc_mel, _, _ =
        Camavel_cli.Cmd_new.run_new
          {
            target_dir = mel_dir;
            package_name = None;
            db = Camavel_cli.Cmd_new.Sqlite;
            melange = true;
            react = false;
            minimal = false;
            framework_path = None;
            force = false;
            json = true;
          }
      in
      Alcotest.(check int)
        "new Melange exits 0" 0
        (Camavel_cli.Exit_code.to_int rc_mel);
      let ctx_mel =
        Result.get_ok (Camavel_cli.Project_context.detect ~start_dir:mel_dir ())
      in
      Alcotest.(check string)
        "standalone Melange_react detected" "melange-react"
        (Camavel_cli.Project_context.frontend_to_string ctx_mel.frontend);

      (* Monorepo detection when running inside the Camavel repo *)
      let repo_root_opt =
        let rec walk d =
          if
            Sys.file_exists
              (Filename.concat d "starter-react/resources/js/app.tsx")
            && Sys.file_exists (Filename.concat d "packages/camavel/dune")
          then Some d
          else
            let p = Filename.dirname d in
            if String.equal p d then None else walk p
        in
        walk (Sys.getcwd ())
      in
      (match repo_root_opt with
      | None -> ()
      | Some repo_root ->
          let m_react =
            Result.get_ok
              (Camavel_cli.Project_context.detect
                 ~start_dir:(Filename.concat repo_root "starter-react")
                 ())
          in
          Alcotest.(check string)
            "monorepo starter-react -> react-ts" "react-ts"
            (Camavel_cli.Project_context.frontend_to_string m_react.frontend);
          Alcotest.(check string)
            "monorepo starter-react worker_target" "starter-react/bin/main.bc"
            m_react.worker_target;
          let m_vue =
            Result.get_ok
              (Camavel_cli.Project_context.detect
                 ~start_dir:(Filename.concat repo_root "starter")
                 ())
          in
          Alcotest.(check string)
            "monorepo starter -> vue-ts" "vue-ts"
            (Camavel_cli.Project_context.frontend_to_string m_vue.frontend);
          let m_mel =
            Result.get_ok
              (Camavel_cli.Project_context.detect
                 ~start_dir:(Filename.concat repo_root "starter-melange")
                 ())
          in
          Alcotest.(check string)
            "monorepo starter-melange -> melange-react" "melange-react"
            (Camavel_cli.Project_context.frontend_to_string m_mel.frontend);
          (* App_introspect prefers starter-react/bin/main.exe inside starter-react/ *)
          let built_react_exe =
            Filename.concat repo_root
              "_build/default/starter-react/bin/main.exe"
          in
          if Sys.file_exists built_react_exe then (
            let orig_cwd = Sys.getcwd () in
            Sys.chdir (Filename.concat repo_root "starter-react");
            Fun.protect
              ~finally:(fun () -> Sys.chdir orig_cwd)
              (fun () ->
                let resolved =
                  Result.get_ok
                    (Camavel_cli.App_introspect.resolve_app_binary ())
                in
                Alcotest.(check bool)
                  "App_introspect resolves starter-react/bin/main.exe" true
                  (contains_sub resolved "starter-react/bin/main."))));

      (* 4. Cmd_contract_generate.run_in_process_for_target ~target:React *)
      let fixtures_dir =
        let candidates =
          [
            "../../../starter/test/fixtures/contracts";
            "starter/test/fixtures/contracts";
          ]
        in
        match List.find_opt Sys.file_exists candidates with
        | Some d -> d
        | None ->
            Alcotest.fail "Could not locate starter/test/fixtures/contracts"
      in
      let gen_out = Filename.concat tmp "react_gen" in
      let all_contracts =
        Starter_shared.Posts_contract.all @ Starter_shared.Auth_contract.all
      in
      let all_routes = Starter_app.Application.route_meta in
      let rc_gen, env_gen, _ =
        Camavel_cli.Cmd_contract_generate.run_in_process_for_target
          ~target:Camavel_http.Contract_ts.React ~output_dir:gen_out
          ~fixtures_dir ~check:false ~contracts:all_contracts ~routes:all_routes
      in
      Alcotest.(check int)
        "react contract:generate exits 0" 0
        (Camavel_cli.Exit_code.to_int rc_gen);
      Alcotest.(check string)
        "react contract:generate target" "react"
        Yojson.Safe.Util.(member "target" env_gen.data |> to_string);
      let patch_ts = read_file (Filename.concat gen_out "patch.ts") in
      Alcotest.(check bool)
        "react patch.ts has zero vue imports" false
        (contains_sub patch_ts "from \"vue\"");
      Alcotest.(check bool)
        "react patch.ts exports buildPatchPayload" true
        (contains_sub patch_ts "export function buildPatchPayload"))

let () =
  Alcotest.run "camavel_cli_unit"
    [
      ( "registry",
        [
          Alcotest.test_case "all 32 canonical commands implemented" `Quick
            test_all_32_canonical_commands_implemented;
          Alcotest.test_case "queue:work CSV parsing and in-process runner"
            `Quick test_queue_csv_parser_and_in_process_runner;
        ] );
      ( "doctor",
        [
          Alcotest.test_case "healthy, optional postgres, missing required"
            `Quick test_doctor_healthy_and_missing;
          Alcotest.test_case
            "version floors: SQLite, PostgreSQL, Node, OCaml 5.5.x, Dune 3.25.x"
            `Quick test_doctor_version_floors;
          Alcotest.test_case "contract:generate melange_direct mode" `Quick
            test_contract_generate_melange_direct;
        ] );
      ( "generators",
        [
          Alcotest.test_case "make:* module name validation and guards" `Quick
            test_make_name_validation;
          Alcotest.test_case "new package slug validation" `Quick
            test_new_package_slug_validation;
          Alcotest.test_case
            "make:* pluralizer, PascalCase TS/Inertia names, and root .env"
            `Quick test_make_pluralizer_pascal_and_cli_defaults;
          Alcotest.test_case
            "new --react, conflict exit 2, Project_context, App_introspect, \
             and React contract:generate"
            `Quick test_react_new_conflict_detect_and_contract_gen;
        ] );
      ( "dev_supervisor",
        [
          Alcotest.test_case "watch exclusions, path normalization, overlays"
            `Quick test_dev_supervisor_helpers;
        ] );
      ( "skills",
        [
          Alcotest.test_case "snippet parser and ignore guard" `Quick
            test_skills_snippet_parser;
        ] );
      ( "tinker_dev",
        [
          Alcotest.test_case "Starter_app.Dev.with_tx SQLite + PG zero leaks"
            `Quick test_dev_with_tx_sqlite_and_postgres;
        ] );
    ]
