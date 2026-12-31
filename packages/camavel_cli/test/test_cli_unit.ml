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

let capture_stdout f =
  let tmp =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_capture_%d_%d" (Unix.getpid ()) (Random.bits ()))
  in
  let old = Unix.dup Unix.stdout in
  let fd =
    Unix.openfile tmp [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o600
  in
  Unix.dup2 fd Unix.stdout;
  Unix.close fd;
  let finally () =
    flush stdout;
    Unix.dup2 old Unix.stdout;
    Unix.close old
  in
  let rc = Fun.protect ~finally f in
  let out = In_channel.with_open_bin tmp In_channel.input_all in
  (try Unix.unlink tmp with _ -> ());
  (rc, out)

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

let test_doctor_cli () =
  let rc, out =
    capture_stdout (fun () ->
        Camavel_cli.Cli_runner.run
          ~registry:(Camavel_cli.Cli_runner.default_registry ())
          ~argv:[| "camavel"; "doctor"; "--json" |]
          ())
  in
  Alcotest.(check bool) "doctor CLI exit 0 or 1" true (rc = 0 || rc = 1);
  let json = Yojson.Safe.from_string out in
  Alcotest.(check bool)
    "doctor CLI ok matches exit" true
    (Yojson.Safe.Util.(json |> member "ok" |> to_bool) = (rc = 0));
  let checks =
    Yojson.Safe.Util.(json |> member "data" |> member "checks" |> to_list)
  in
  Alcotest.(check bool) "doctor CLI checks present" true (checks <> []);
  let statuses =
    List.map
      (fun c -> Yojson.Safe.Util.(c |> member "status" |> to_string))
      checks
  in
  Alcotest.(check bool)
    "doctor CLI statuses known" true
    (List.for_all (fun s -> List.mem s [ "pass"; "warn"; "fail" ]) statuses)

let test_doctor_default_probe_runner () =
  let r = Camavel_cli.Cmd_doctor.default_probe_runner () in
  Alcotest.(check bool) "default file_exists root" true (r.file_exists "/");
  Alcotest.(check bool)
    "default file_exists missing" false
    (r.file_exists "/definitely/missing/camavel-doctor-path");
  (match r.which "sh" with
  | Some path ->
      Alcotest.(check bool) "which sh is non-empty" true (String.length path > 0)
  | None -> Alcotest.fail "default probe runner did not find sh");
  (match r.capture_line "sh" [ "-c"; "printf '5.5.2\n'" ] with
  | Some out ->
      Alcotest.(check bool)
        "capture line trimmed" true
        (String.length out > 0 && out.[String.length out - 1] <> '\n')
  | None -> Alcotest.fail "default probe runner could not run sh");
  Alcotest.(check bool)
    "native resolution record" true
    (List.length r.native_resolution.library_dirs >= 0);
  ignore r.is_macos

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
  (* Node >= 22.12.0 floor *)
  assert_check_status ~label:"node 20.19.0 fails" ~require_postgres:false
    (with_override "node" "v20.19.0")
    "node_and_npm" false "fail";
  assert_check_status ~label:"node 22.11.9 fails" ~require_postgres:false
    (with_override "node" "v22.11.9")
    "node_and_npm" false "fail";
  assert_check_status ~label:"node 22.12.0 passes" ~require_postgres:false
    (with_override "node" "v22.12.0")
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

let with_cli_temp_dir prefix fn =
  let rec rm_rf path =
    if Sys.file_exists path then
      if Sys.is_directory path then (
        Array.iter (fun n -> rm_rf (Filename.concat path n)) (Sys.readdir path);
        Unix.rmdir path)
      else Unix.unlink path
  in
  let dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "%s_%d_%06x" prefix (Unix.getpid ())
         (Random.bits () land 0xFFFFFF))
  in
  rm_rf dir;
  Unix.mkdir dir 0o755;
  Fun.protect
    ~finally:(fun () -> try rm_rf dir with _ -> ())
    (fun () -> fn dir)

let write_cli_file path content =
  let rec mkdir_p p =
    if p = "" || p = "." || p = "/" || Sys.file_exists p then ()
    else (
      mkdir_p (Filename.dirname p);
      try Unix.mkdir p 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
  in
  mkdir_p (Filename.dirname path);
  Out_channel.with_open_bin path (fun oc ->
      Out_channel.output_string oc content)

let json_int j key = Yojson.Safe.Util.(j |> member key |> to_int)
let json_float j key = Yojson.Safe.Util.(j |> member key |> to_float)
let json_string j key = Yojson.Safe.Util.(j |> member key |> to_string)
let json_bool j key = Yojson.Safe.Util.(j |> member key |> to_bool)
let json_member j key = Yojson.Safe.Util.member key j

let test_dev_supervisor_overlay_states () =
  let mk_diag ?loc ?(related = []) ~id ~severity ~message () :
      Camavel_cli.Dev_supervisor.Diagnostic.t =
    { id; severity; loc; message; related }
  in
  let loc =
    {
      Camavel_cli.Dev_supervisor.Diagnostic.path = "app/main.ml";
      start_line = 3;
      start_col = 7;
      stop_line = 3;
      stop_col = 15;
    }
  in
  let diag_with_loc =
    mk_diag ~loc ~related:[ "app/other.ml:9: hint" ] ~id:11
      ~severity:Camavel_cli.Dev_supervisor.Diagnostic.Error
      ~message:"This expression has type <script>alert(1)</script>" ()
  in
  let diag_without_loc =
    mk_diag ~id:12 ~severity:Camavel_cli.Dev_supervisor.Diagnostic.Warning
      ~message:"Unused value warning" ()
  in

  (* Diagnostic.to_yojson covers both located and location-free diagnostics. *)
  let j_loc = Camavel_cli.Dev_supervisor.Diagnostic.to_yojson diag_with_loc in
  Alcotest.(check int) "diagnostic id" 11 (json_int j_loc "id");
  Alcotest.(check string)
    "diagnostic severity" "error"
    (json_string j_loc "severity");
  Alcotest.(check string)
    "diagnostic path" "app/main.ml" (json_string j_loc "path");
  Alcotest.(check int) "diagnostic startLine" 3 (json_int j_loc "startLine");
  Alcotest.(check bool)
    "diagnostic related is array" true
    (match json_member j_loc "related" with `List _ -> true | _ -> false);
  let j_no_loc =
    Camavel_cli.Dev_supervisor.Diagnostic.to_yojson diag_without_loc
  in
  Alcotest.(check string)
    "location-free severity" "warning"
    (json_string j_no_loc "severity");
  Alcotest.(check bool)
    "location-free path is null" true
    (match json_member j_no_loc "path" with `Null -> true | _ -> false);

  (* Located diagnostic renders an excerpt, related list, and escapes HTML. *)
  with_cli_temp_dir "camavel_dev_overlay" (fun dir ->
      let src_path = Filename.concat dir "excerpt.ml" in
      write_cli_file src_path
        "let one = 1\nlet two = 2\nlet three = missing_name\nlet four = 4\n";
      let excerpt_loc =
        {
          Camavel_cli.Dev_supervisor.Diagnostic.path = src_path;
          start_line = 3;
          start_col = 12;
          stop_line = 3;
          stop_col = 24;
        }
      in
      let diag =
        mk_diag ~loc:excerpt_loc ~related:[ "see also helper.ml:4" ] ~id:1
          ~severity:Camavel_cli.Dev_supervisor.Diagnostic.Error
          ~message:"Unbound value missing_name" ()
      in
      let st =
        Camavel_cli.Dev_supervisor.Build_failed
          { diagnostics = [ diag ]; failed_at_s = 123.5 }
      in
      let html = Camavel_cli.Dev_supervisor.Overlay.render_html st in
      Alcotest.(check bool)
        "build failure title" true
        (contains_sub html "Compilation error");
      Alcotest.(check bool)
        "build failed badge" true
        (contains_sub html "Build failed");
      Alcotest.(check bool)
        "diagnostic message rendered" true
        (contains_sub html "Unbound value missing_name");
      Alcotest.(check bool)
        "workspace path and position rendered" true
        (contains_sub html (src_path ^ ":3:12"));
      Alcotest.(check bool)
        "source excerpt rendered" true
        (contains_sub html "let three = missing_name");
      Alcotest.(check bool)
        "error line highlighted" true
        (contains_sub html "class=\"hl\"");
      Alcotest.(check bool)
        "related diagnostic rendered" true
        (contains_sub html "see also helper.ml:4");

      let j = Camavel_cli.Dev_supervisor.Overlay.render_json st in
      let j = Yojson.Safe.from_string j in
      Alcotest.(check string)
        "build failure state" "build_failed" (json_string j "state");
      Alcotest.(check int) "build failure status" 500 (json_int j "status");
      Alcotest.(check (float 0.001))
        "failedAt echoed" 123.5 (json_float j "failedAt");

      (* Location-free diagnostics render severity text only. *)
      let st_noloc =
        Camavel_cli.Dev_supervisor.Build_failed
          { diagnostics = [ diag_without_loc ]; failed_at_s = 0.0 }
      in
      let html_noloc =
        Camavel_cli.Dev_supervisor.Overlay.render_html st_noloc
      in
      Alcotest.(check bool)
        "location-free diagnostic shows severity" true
        (contains_sub html_noloc "warning");
      Alcotest.(check bool)
        "location-free diagnostic still shows message" true
        (contains_sub html_noloc "Unused value warning");

      (* Zero structured diagnostics must not produce an empty card set. *)
      let html_empty =
        Camavel_cli.Dev_supervisor.Overlay.render_html
          (Camavel_cli.Dev_supervisor.Build_failed
             { diagnostics = []; failed_at_s = 0.0 })
      in
      Alcotest.(check bool)
        "empty build failure explains absence of diagnostics" true
        (contains_sub html_empty
           "Compilation failed without structured diagnostics."));

  (* Worker crash overlays cover populated and empty stderr tails. *)
  let crashed =
    Camavel_cli.Dev_supervisor.Worker_crashed
      {
        generation = 3;
        exit_status = "exited(7)";
        stderr_tail = "Fatal error: database unavailable";
      }
  in
  let html = Camavel_cli.Dev_supervisor.Overlay.render_html crashed in
  Alcotest.(check bool)
    "worker crash title" true
    (contains_sub html "Worker startup failure");
  Alcotest.(check bool)
    "worker crash badge" true
    (contains_sub html "Worker crashed");
  Alcotest.(check bool)
    "worker crash generation" true
    (contains_sub html "Worker generation 3 exited (exited(7))");
  Alcotest.(check bool)
    "worker crash stderr" true
    (contains_sub html "Fatal error: database unavailable");
  let j_crash =
    Camavel_cli.Dev_supervisor.Overlay.render_json crashed
    |> Yojson.Safe.from_string
  in
  Alcotest.(check string)
    "worker crash state" "worker_crashed"
    (json_string j_crash "state");
  Alcotest.(check int) "worker crash status" 500 (json_int j_crash "status");
  Alcotest.(check int)
    "worker crash json generation" 3
    (json_int j_crash "generation");
  Alcotest.(check string)
    "worker crash exit status" "exited(7)"
    (json_string j_crash "exitStatus");
  Alcotest.(check bool)
    "empty worker stderr explained" true
    (contains_sub
       (Camavel_cli.Dev_supervisor.Overlay.render_html
          (Camavel_cli.Dev_supervisor.Worker_crashed
             { generation = 1; exit_status = "signaled(9)"; stderr_tail = " " }))
       "(stderr was empty)");

  let starting = Camavel_cli.Dev_supervisor.Starting in
  Alcotest.(check bool)
    "starting title" true
    (contains_sub
       (Camavel_cli.Dev_supervisor.Overlay.render_html starting)
       "Starting development server");
  Alcotest.(check bool)
    "starting explains progress" true
    (contains_sub
       (Camavel_cli.Dev_supervisor.Overlay.render_html starting)
       "Initial build and worker startup are in progress.");
  Alcotest.(check string)
    "starting json state" "starting"
    ( Camavel_cli.Dev_supervisor.Overlay.render_json starting
    |> Yojson.Safe.from_string
    |> fun j -> json_string j "state" );
  Alcotest.(check int)
    "starting json status" 503
    ( Camavel_cli.Dev_supervisor.Overlay.render_json starting
    |> Yojson.Safe.from_string
    |> fun j -> json_int j "status" );

  let swapping_first =
    Camavel_cli.Dev_supervisor.Swapping
      { previous_generation = None; next_generation = 5 }
  in
  let html_swap =
    Camavel_cli.Dev_supervisor.Overlay.render_html swapping_first
  in
  Alcotest.(check bool)
    "swapping title" true
    (contains_sub html_swap "Reloading worker");
  Alcotest.(check bool)
    "swapping generation" true
    (contains_sub html_swap "Waiting for worker generation 5.");
  let j_swap =
    Camavel_cli.Dev_supervisor.Overlay.render_json swapping_first
    |> Yojson.Safe.from_string
  in
  Alcotest.(check string)
    "swapping state" "swapping"
    (json_string j_swap "state");
  Alcotest.(check bool)
    "first swap previousGeneration null" true
    (match json_member j_swap "previousGeneration" with
    | `Null -> true
    | _ -> false);
  let j_swap_prev =
    Camavel_cli.Dev_supervisor.Overlay.render_json
      (Camavel_cli.Dev_supervisor.Swapping
         { previous_generation = Some 4; next_generation = 5 })
    |> Yojson.Safe.from_string
  in
  Alcotest.(check int)
    "later swap previousGeneration" 4
    (json_int j_swap_prev "previousGeneration");

  let healthy_unix =
    Camavel_cli.Dev_supervisor.Healthy
      { generation = 2; pid = 1234; socket_path = Some "/tmp/worker-2.sock" }
  in
  let html_healthy =
    Camavel_cli.Dev_supervisor.Overlay.render_html healthy_unix
  in
  Alcotest.(check bool)
    "healthy title" true
    (contains_sub html_healthy "Healthy");
  Alcotest.(check bool)
    "healthy pid" true
    (contains_sub html_healthy "Worker generation 2 (PID 1234) is active.");
  let j_healthy =
    Camavel_cli.Dev_supervisor.Overlay.render_json healthy_unix
    |> Yojson.Safe.from_string
  in
  Alcotest.(check string)
    "healthy state" "healthy"
    (json_string j_healthy "state");
  Alcotest.(check int) "healthy status" 200 (json_int j_healthy "status");
  Alcotest.(check string)
    "healthy socket path" "/tmp/worker-2.sock"
    (json_string j_healthy "socketPath");
  let j_healthy_socketless =
    Camavel_cli.Dev_supervisor.Overlay.render_json
      (Camavel_cli.Dev_supervisor.Healthy
         { generation = 1; pid = 2; socket_path = None })
    |> Yojson.Safe.from_string
  in
  Alcotest.(check bool)
    "socketless healthy has null socketPath" true
    (match json_member j_healthy_socketless "socketPath" with
    | `Null -> true
    | _ -> false);

  (* Path normalization handles trailing roots, cwd prefixes, and _build. *)
  Alcotest.(check string)
    "normalize absolute _build path" "starter/app.ml"
    (Camavel_cli.Dev_supervisor.normalize_source_path ~dune_root:"/repo"
       "/repo/_build/default/starter/app.ml");
  Alcotest.(check string)
    "normalize trailing-slash root" "starter/app.ml"
    (Camavel_cli.Dev_supervisor.normalize_source_path ~dune_root:"/repo/"
       "/repo/starter/app.ml");
  Alcotest.(check string)
    "normalize already-relative path" "starter/app.ml"
    (Camavel_cli.Dev_supervisor.normalize_source_path ~dune_root:"/repo"
       "starter/app.ml");
  let excls = Camavel_cli.Dev_supervisor.watch_exclusions in
  Alcotest.(check int) "watch exclusion count" 14 (List.length excls);
  let uniq = List.sort_uniq String.compare excls in
  Alcotest.(check int) "watch exclusions unique" 14 (List.length uniq)

let test_route_list_metadata_roundtrip () =
  let open Camavel_shared in
  let route : Route.Meta.t =
    {
      name = "users.show";
      group = Route.Group.Api;
      meth = Route.Method.GET;
      access = "public";
      pattern = "/api/users/:id";
      params = [ { Route.Meta.name = "id"; ts_type = "string" } ];
    }
  in
  let json = Camavel_cli.Cmd_route_list.route_meta_to_yojson route in
  let parsed =
    Camavel_cli.Cmd_route_list.route_meta_of_yojson json |> Result.get_ok
  in
  Alcotest.(check string) "roundtrip name" route.name parsed.name;
  Alcotest.(check string)
    "roundtrip group" "api"
    (Route.Group.to_string parsed.group);
  Alcotest.(check string)
    "roundtrip method" "GET"
    (Route.Method.to_string parsed.meth);
  Alcotest.(check string) "roundtrip access" route.access parsed.access;
  Alcotest.(check string) "roundtrip pattern" route.pattern parsed.pattern;
  Alcotest.(check int) "roundtrip params" 1 (List.length parsed.params);

  let bad_cases =
    [
      (`String "nope", "Expected JSON object for route metadata");
      (`Assoc [ ("name", `String "x") ], "Missing required fields");
      ( `Assoc
          [
            ("name", `String "x");
            ("group", `String "unknown-group");
            ("method", `String "GET");
            ("access", `String "public");
            ("pattern", `String "/");
            ("params", `List []);
          ],
        "Unknown route group" );
      ( `Assoc
          [
            ("name", `String "x");
            ("group", `String "web");
            ("method", `String "BOGUS");
            ("access", `String "public");
            ("pattern", `String "/");
            ("params", `List []);
          ],
        "Unknown HTTP method" );
      ( `Assoc
          [
            ("name", `String "x");
            ("group", `String "web");
            ("method", `String "GET");
            ("access", `String "public");
            ("pattern", `String "/");
            ( "params",
              `List [ `Assoc [ ("name", `String "id"); ("tsType", `Int 1) ] ] );
          ],
        "Invalid route param metadata JSON" );
      ( `Assoc
          [
            ("name", `String "x");
            ("group", `String "web");
            ("method", `String "GET");
            ("access", `String "public");
            ("pattern", `String "/");
            ("params", `List [ `String "bad" ]);
          ],
        "Expected JSON object for route param metadata" );
    ]
  in
  List.iter
    (fun (json, expected) ->
      match Camavel_cli.Cmd_route_list.route_meta_of_yojson json with
      | Ok _ -> Alcotest.fail ("Expected route metadata error: " ^ expected)
      | Error msg ->
          Alcotest.(check bool)
            ("route metadata error contains: " ^ expected)
            true
            (contains_sub msg expected))
    bad_cases;

  let dup = [ route; { route with name = "users.show.again" } ] in
  let code, env, _ = Camavel_cli.Cmd_route_list.run_with_routes dup in
  Alcotest.(check int)
    "duplicate route validation exit 1" 1
    (Camavel_cli.Exit_code.to_int code);
  Alcotest.(check bool) "duplicate route envelope ok=false" false env.ok;
  let code_ok, env_ok, _ =
    Camavel_cli.Cmd_route_list.run_with_routes [ route ]
  in
  Alcotest.(check int)
    "route list exit 0" 0
    (Camavel_cli.Exit_code.to_int code_ok);
  Alcotest.(check bool) "route list envelope ok" true env_ok.ok;
  let routes_json = json_member env_ok.data "routes" in
  Alcotest.(check int)
    "route list data count" 1
    (match routes_json with `List xs -> List.length xs | _ -> 0);
  let filtered_code, filtered_env, _ =
    Camavel_cli.Cmd_route_list.run_with_routes ~group:Route.Group.Web [ route ]
  in
  Alcotest.(check int)
    "route group filter exit 0" 0
    (Camavel_cli.Exit_code.to_int filtered_code);
  Alcotest.(check bool)
    "route group filter keeps envelope ok" true filtered_env.ok

let test_healthcheck_run_probe () =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  let clock = Eio.Stdenv.clock env in
  let serve_once ~response fn =
    Eio.Switch.run @@ fun sw ->
    let server =
      Eio.Net.listen ~sw ~backlog:8 net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
    in
    let port =
      match Eio.Net.listening_addr server with
      | `Tcp (_, p) -> p
      | `Unix _ -> Alcotest.fail "expected TCP listener"
    in
    Eio.Fiber.fork ~sw (fun () ->
        let flow, _ = Eio.Net.accept ~sw server in
        let reader = Eio.Buf_read.of_flow ~max_size:4096 flow in
        let strip_cr s =
          let len = String.length s in
          if len > 0 && s.[len - 1] = '\r' then String.sub s 0 (len - 1) else s
        in
        let rec drain_headers () =
          if strip_cr (Eio.Buf_read.line reader) <> "" then drain_headers ()
        in
        drain_headers ();
        Eio.Flow.copy_string response flow;
        Eio.Flow.shutdown flow `Send);
    Fun.protect ~finally:(fun () -> Eio.Net.close server) (fun () -> fn port)
  in
  serve_once
    ~response:
      "HTTP/1.1 200 OK\r\n\
       Content-Type: application/json\r\n\
       Content-Length: 11\r\n\
       \r\n\
       {\"ok\":true}"
  @@ fun port ->
  let code, env, lines =
    Camavel_cli.Cmd_healthcheck.run_probe ~net ~clock
      ~url:(Printf.sprintf "http://127.0.0.1:%d/healthz" port)
      ~timeout_s:2.0
  in
  Alcotest.(check int)
    "healthcheck 200 exit 0" 0
    (Camavel_cli.Exit_code.to_int code);
  Alcotest.(check bool) "healthcheck 200 ok" true env.ok;
  Alcotest.(check int)
    "healthcheck status code" 200
    (json_int env.data "statusCode");
  Alcotest.(check bool)
    "healthcheck healthy" true
    (json_bool env.data "healthy");
  Alcotest.(check bool)
    "healthcheck body parsed as JSON" true
    (match json_member env.data "body" with `Assoc _ -> true | _ -> false);
  Alcotest.(check bool)
    "healthcheck emits human line" true
    (match lines with l :: _ -> contains_sub l "healthcheck ok" | [] -> false);

  serve_once
    ~response:
      "HTTP/1.1 503 Service Unavailable\r\nContent-Length: 7\r\n\r\nnot-jsn"
  @@ fun port ->
  let code, env, _ =
    Camavel_cli.Cmd_healthcheck.run_probe ~net ~clock
      ~url:(Printf.sprintf "http://127.0.0.1:%d/readyz" port)
      ~timeout_s:2.0
  in
  Alcotest.(check int)
    "healthcheck 503 exit 1" 1
    (Camavel_cli.Exit_code.to_int code);
  Alcotest.(check bool) "healthcheck 503 ok=false" false env.ok;
  Alcotest.(check int)
    "healthcheck 503 status" 503
    (json_int env.data "statusCode");
  Alcotest.(check bool)
    "healthcheck non-JSON body preserved" true
    (json_string env.data "body" = "not-jsn");

  serve_once ~response:"HTTP/1.1 200 OK\r\n\r\nbody-until-eof" @@ fun port ->
  let code, env, _ =
    Camavel_cli.Cmd_healthcheck.run_probe ~net ~clock
      ~url:(Printf.sprintf "http://127.0.0.1:%d/" port)
      ~timeout_s:2.0
  in
  Alcotest.(check int)
    "healthcheck eof body exit 0" 0
    (Camavel_cli.Exit_code.to_int code);
  Alcotest.(check string)
    "healthcheck eof body read" "body-until-eof"
    (json_string env.data "body");

  serve_once ~response:"BOGUS\r\n\r\n" @@ fun port ->
  let code, env, _ =
    Camavel_cli.Cmd_healthcheck.run_probe ~net ~clock
      ~url:(Printf.sprintf "http://127.0.0.1:%d/" port)
      ~timeout_s:2.0
  in
  Alcotest.(check int)
    "healthcheck malformed status exit 4" 4
    (Camavel_cli.Exit_code.to_int code);
  Alcotest.(check bool) "healthcheck malformed status ok=false" false env.ok;

  let code, env, _ =
    Camavel_cli.Cmd_healthcheck.run_probe ~net ~clock ~url:"http://127.0.0.1:1/"
      ~timeout_s:Float.nan
  in
  Alcotest.(check int)
    "healthcheck nan timeout exit 2" 2
    (Camavel_cli.Exit_code.to_int code);
  Alcotest.(check bool) "healthcheck nan timeout ok=false" false env.ok;

  serve_once ~response:"HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\n{}"
  @@ fun port ->
  let url = Printf.sprintf "http://127.0.0.1:%d" port in
  let code, env, _ =
    Camavel_cli.Cmd_healthcheck.run_probe ~net ~clock ~url ~timeout_s:2.0
  in
  Alcotest.(check int)
    ("healthcheck default path exit 0: " ^ url)
    0
    (Camavel_cli.Exit_code.to_int code);
  Alcotest.(check bool) ("healthcheck default path ok: " ^ url) true env.ok;

  serve_once ~response:"HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\n{}"
  @@ fun port ->
  let url = Printf.sprintf "http://127.0.0.1:%d/healthz?probe=1" port in
  let code, env, _ =
    Camavel_cli.Cmd_healthcheck.run_probe ~net ~clock ~url ~timeout_s:2.0
  in
  Alcotest.(check int)
    ("healthcheck query path exit 0: " ^ url)
    0
    (Camavel_cli.Exit_code.to_int code);
  Alcotest.(check bool) ("healthcheck query path ok: " ^ url) true env.ok;

  List.iter
    (fun (url, expected) ->
      let code, env, lines =
        Camavel_cli.Cmd_healthcheck.run_probe ~net ~clock ~url ~timeout_s:0.25
      in
      Alcotest.(check int)
        ("healthcheck bad url exit 2: " ^ url)
        2
        (Camavel_cli.Exit_code.to_int code);
      Alcotest.(check bool)
        ("healthcheck bad url ok=false: " ^ url)
        false env.ok;
      Alcotest.(check bool)
        ("healthcheck bad url diagnostics: " ^ url)
        true
        (match lines with l :: _ -> contains_sub l expected | [] -> false))
    [
      ("", "empty");
      ("ftp://example.com", "http");
      ("https://example.com", "http");
    ];

  let code, env, _ =
    Camavel_cli.Cmd_healthcheck.run_probe ~net ~clock
      ~url:"http://127.0.0.1:1/healthz" ~timeout_s:0.2
  in
  Alcotest.(check int)
    "healthcheck connection refusal exit 4" 4
    (Camavel_cli.Exit_code.to_int code);
  Alcotest.(check bool) "healthcheck connection refusal ok=false" false env.ok

let test_healthcheck_cli_usage () =
  let run args =
    Camavel_cli.Cli_runner.run
      ~registry:(Camavel_cli.Cli_runner.default_registry ())
      ~argv:(Array.of_list ("camavel" :: args))
      ()
  in
  Alcotest.(check int)
    "healthcheck CLI invalid probe exit 2" 2
    (run [ "healthcheck"; "--probe"; "bogus"; "--json" ]);
  Alcotest.(check int)
    "healthcheck CLI zero timeout exit 2" 2
    (run [ "healthcheck"; "--timeout-ms"; "0"; "--json" ]);
  Alcotest.(check int)
    "healthcheck CLI invalid URL exit 2" 2
    (run [ "healthcheck"; "--url"; "ftp://example.com"; "--json" ])

let test_contract_generate_in_process () =
  with_cli_temp_dir "camavel_contract_gen" (fun dir ->
      let fixtures_dir =
        match
          List.find_opt Sys.file_exists
            [
              "../../../starter/test/fixtures/contracts";
              "starter/test/fixtures/contracts";
            ]
        with
        | Some d -> d
        | None ->
            Alcotest.fail "Could not locate starter/test/fixtures/contracts"
      in
      let out_dir = Filename.concat dir "out" in
      let contracts =
        Starter_shared.Posts_contract.all @ Starter_shared.Auth_contract.all
      in
      let routes = Starter_app.Application.route_meta in
      let code, env, _ =
        Camavel_cli.Cmd_contract_generate.run_in_process ~output_dir:out_dir
          ~fixtures_dir ~check:false ~contracts ~routes
      in
      Alcotest.(check int)
        "contract generate exit 0" 0
        (Camavel_cli.Exit_code.to_int code);
      Alcotest.(check bool) "contract generate ok" true env.ok;
      List.iter
        (fun name ->
          Alcotest.(check bool)
            ("generated " ^ name ^ " exists")
            true
            (Sys.file_exists (Filename.concat out_dir name)))
        [ "patch.ts"; "routes.ts"; "scalars.ts"; "types.ts" ];

      let check_code, check_env, _ =
        Camavel_cli.Cmd_contract_generate.run_in_process ~output_dir:out_dir
          ~fixtures_dir ~check:true ~contracts ~routes
      in
      Alcotest.(check int)
        "contract check exits 0 when current" 0
        (Camavel_cli.Exit_code.to_int check_code);
      Alcotest.(check bool) "contract check ok when current" true check_env.ok;

      write_cli_file (Filename.concat out_dir "types.ts") "// drift\n";
      let drift_code, drift_env, lines =
        Camavel_cli.Cmd_contract_generate.run_in_process ~output_dir:out_dir
          ~fixtures_dir ~check:true ~contracts ~routes
      in
      Alcotest.(check int)
        "contract check drift exits 1" 1
        (Camavel_cli.Exit_code.to_int drift_code);
      Alcotest.(check bool) "contract check drift ok=false" false drift_env.ok;
      Alcotest.(check bool)
        "contract check drift reports a line" true
        (match lines with _ :: _ -> true | [] -> false);
      let missing_code, missing_env, _ =
        Camavel_cli.Cmd_contract_generate.run_in_process
          ~output_dir:(Filename.concat dir "missing")
          ~fixtures_dir ~check:true ~contracts ~routes
      in
      Alcotest.(check int)
        "contract check missing output exits 1" 1
        (Camavel_cli.Exit_code.to_int missing_code);
      Alcotest.(check bool)
        "contract check missing ok=false" false missing_env.ok;
      (* Fixture, route, and IO error branches. *)
      let empty_fixtures = Filename.concat dir "empty-fixtures" in
      Unix.mkdir empty_fixtures 0o755;
      let fix_code, fix_env, _ =
        Camavel_cli.Cmd_contract_generate.run_in_process
          ~output_dir:(Filename.concat dir "fix-out")
          ~fixtures_dir:empty_fixtures ~check:false ~contracts ~routes:[]
      in
      Alcotest.(check int)
        "fixture error exits 1" 1
        (Camavel_cli.Exit_code.to_int fix_code);
      Alcotest.(check bool) "fixture error ok=false" false fix_env.ok;
      let duplicate_routes =
        match routes with
        | r :: _ -> [ r; { r with Camavel_shared.Route.Meta.name = r.name } ]
        | [] -> []
      in
      let dup_code, dup_env, _ =
        Camavel_cli.Cmd_contract_generate.run_in_process
          ~output_dir:(Filename.concat dir "dup-out")
          ~fixtures_dir ~check:false ~contracts ~routes:duplicate_routes
      in
      Alcotest.(check int)
        "duplicate route exits 1" 1
        (Camavel_cli.Exit_code.to_int dup_code);
      Alcotest.(check bool) "duplicate route ok=false" false dup_env.ok;
      let file_out = Filename.concat dir "not-a-dir" in
      write_cli_file file_out "x";
      let io_code, io_env, _ =
        Camavel_cli.Cmd_contract_generate.run_in_process ~output_dir:file_out
          ~fixtures_dir ~check:false ~contracts ~routes:[]
      in
      Alcotest.(check int)
        "IO error exits 2" 2
        (Camavel_cli.Exit_code.to_int io_code);
      Alcotest.(check bool) "IO error ok=false" false io_env.ok)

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
  (match
     Camavel_cli.Cmd_skills.extract_ocaml_snippets ~skill:"sample" md_ignore
   with
  | Ok _ -> Alcotest.fail "Expected ocaml ignore to be rejected"
  | Error findings ->
      Alcotest.(check bool)
        "disallowed_ignore_tag reported" true
        (List.exists
           (fun (f : Camavel_cli.Cmd_skills.finding) ->
             f.rule = "disallowed_ignore_tag")
           findings));

  let md_languages =
    "# Mixed\n\n\
     ```bash\n\
     echo skipped\n\
     ```\n\n\
     ```mlx\n\
     let view = <div />\n\
     ```\n\n\
     ```tsx\n\
     // expect-error: JSX element type does not have any construct\n\
     const broken: number = <div />;\n\
     ```\n"
  in
  (match
     Camavel_cli.Cmd_skills.extract_ocaml_snippets ~skill:"mixed" md_languages
   with
  | Error _ -> Alcotest.fail "Expected mixed-language extraction to succeed"
  | Ok [ mlx; tsx ] ->
      Alcotest.(check string)
        "mlx language preserved" "mlx"
        (match mlx.lang with
        | Camavel_cli.Cmd_skills.Mlx -> "mlx"
        | Ocaml -> "ocaml"
        | Tsx -> "tsx");
      Alcotest.(check string)
        "tsx language preserved" "tsx"
        (match tsx.lang with
        | Camavel_cli.Cmd_skills.Tsx -> "tsx"
        | Ocaml -> "ocaml"
        | Mlx -> "mlx");
      Alcotest.(check (option string))
        "tsx expect-error parsed"
        (Some "JSX element type does not have any construct") tsx.expect_error;
      Alcotest.(check bool)
        "bash fence skipped" true
        (not (contains_sub mlx.code "echo skipped"))
  | Ok _ -> Alcotest.fail "Expected exactly mlx and tsx snippets");

  let expect_unclosed ~require_check_tag content rule =
    match
      Camavel_cli.Cmd_skills.extract_ocaml_snippets ~require_check_tag
        ~skill:"sample" content
    with
    | Ok _ -> Alcotest.fail ("Expected " ^ rule ^ " finding")
    | Error findings ->
        Alcotest.(check bool)
          (rule ^ " reported") true
          (List.exists
             (fun (f : Camavel_cli.Cmd_skills.finding) -> f.rule = rule)
             findings)
  in
  expect_unclosed ~require_check_tag:false "```ocaml\nlet x = 1\n"
    "unclosed_code_fence";
  expect_unclosed ~require_check_tag:true "```ocaml check\nlet x = 1\n"
    "unclosed_code_fence";

  let md_unclosed_other = "```bash\necho hi\n" in
  (match
     Camavel_cli.Cmd_skills.extract_ocaml_snippets ~skill:"sample"
       md_unclosed_other
   with
  | Ok [] -> ()
  | Ok _ -> Alcotest.fail "Expected no snippets from an unclosed bash fence"
  | Error _ -> Alcotest.fail "Unclosed non-code fence must be ignored");

  let md_crlf =
    "---\r\n\
     name: sample\r\n\
     description: Test.\r\n\
     ---\r\n\
     \r\n\
     ```ocaml\r\n\
     let x = 1\r\n\
     ```\r\n"
  in
  (match
     Camavel_cli.Cmd_skills.extract_ocaml_snippets ~skill:"sample" md_crlf
   with
  | Ok [ snip ] ->
      Alcotest.(check string) "CRLF fences are normalized" "let x = 1" snip.code;
      Alcotest.(check int) "CRLF start line" 7 snip.start_line
  | _ -> Alcotest.fail "Expected one CRLF snippet");

  let md_empty_expect =
    "```ocaml compile-fail\n(* expect-error:   *)\nlet x : int = \"bad\"\n```\n"
  in
  (match
     Camavel_cli.Cmd_skills.extract_ocaml_snippets ~skill:"sample"
       md_empty_expect
   with
  | Ok [ snip ] ->
      Alcotest.(check (option string))
        "empty expect-error ignored" None snip.expect_error
  | _ -> Alcotest.fail "Expected one snippet with empty expect-error");

  (* Docs mode without a check tag must skip code blocks, not fail. *)
  match
    Camavel_cli.Cmd_skills.extract_ocaml_snippets ~require_check_tag:true
      ~skill:"sample" "```ocaml\nlet x = 1\n```\n"
  with
  | Ok [] -> ()
  | Ok _ -> Alcotest.fail "Untagged docs snippet should be skipped"
  | Error _ -> Alcotest.fail "Untagged docs snippet should not be an error"

let mkdir_p_local path =
  let rec loop p =
    if p = "" || p = "." || p = "/" || Sys.file_exists p then ()
    else (
      loop (Filename.dirname p);
      try Unix.mkdir p 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
  in
  loop path

let test_skills_check_findings_project () =
  with_cli_temp_dir "camavel_skills_project" (fun tmp ->
      write_cli_file
        (Filename.concat tmp "dune-project")
        "(lang dune 3.25)\n(name acme_blog)\n";
      write_cli_file
        (Filename.concat tmp "app/dune")
        "(library (name acme_blog_app))\n";
      write_cli_file
        (Filename.concat tmp "shared/dune")
        "(library (name acme_blog_shared))\n";
      write_cli_file
        (Filename.concat tmp "bin/dune")
        "(executable (name main))\n";
      mkdir_p_local (Filename.concat tmp "app");
      let skills_dir = Filename.concat tmp ".agents/skills" in
      let mkdir_p p =
        let rec loop d =
          if d = "" || d = "." || d = "/" || Sys.file_exists d then ()
          else (
            loop (Filename.dirname d);
            Unix.mkdir d 0o755)
        in
        loop p
      in
      ignore mkdir_p;
      let write_skill name content =
        write_cli_file
          (Filename.concat skills_dir (Filename.concat name "SKILL.md"))
          content
      in
      (* Missing: env-and-tx. Mismatched frontmatter: contracts-and-ts. *)
      write_skill "contracts-and-ts"
        "---\n\
         name: something-else\n\
         description: Test.\n\
         ---\n\n\
         ```ocaml\n\
         let x = 1\n\
         ```\n";
      (* Missing name and description. *)
      write_skill "migrations-and-schema"
        "---\ndescription: \n---\n\n```ocaml\nlet x = 1\n```\n";
      (* Forbidden prose, over-long file, and ignore fence. *)
      let long_body =
        String.concat "\n" (List.init 170 (fun i -> "line " ^ string_of_int i))
      in
      write_skill "models-and-queries"
        ("---\n\
          name: models-and-queries\n\
          description: Test.\n\
          ---\n\n\
          This mentions Dream. and an em-dash \xe2\x80\x94 token.\n\n\
          ```ocaml ignore\n\
          let x = 1\n\
          ```\n\n" ^ long_body ^ "\n");
      (* No OCaml snippet. *)
      write_skill "routes-and-pages"
        "---\nname: routes-and-pages\ndescription: Test.\n---\n\nNo code.\n";
      (* Valid frontmatter but no checked docs. *)
      write_skill "testing-and-cli"
        "---\n\
         name: testing-and-cli\n\
         description: Test.\n\
         ---\n\n\
         ```ocaml\n\
         let x = 1\n\
         ```\n\n\
         ```tsx\n\
         const x: number = 1;\n\
         ```\n\n\
         ```mlx\n\
         let view = <div />;\n\
         ```\n";
      let docs_dir = Filename.concat tmp "docs" in
      write_cli_file
        (Filename.concat docs_dir "guide.md")
        "# Guide\n\n\
         ```ocaml\n\
         let ignored = 1\n\
         ```\n\n\
         ```ocaml check\n\
         let ok = 1\n\
         ```\n\n\
         ```ocaml check compile-fail\n\
         let bad : int = \"x\"\n\
         ```\n";
      let code, env, lines =
        Camavel_cli.Cmd_skills.run_skills_check ~root_override:tmp
          ~include_docs:true ~docs_dir ~min_doc_snippets:1
          ~min_doc_compile_fail:1 ~json:true ()
      in
      Alcotest.(check int)
        "skills:check findings exit 1" 1
        (Camavel_cli.Exit_code.to_int code);
      Alcotest.(check bool) "skills:check envelope ok=false" false env.ok;
      let findings =
        Yojson.Safe.Util.(env.data |> member "findings" |> to_list)
      in
      let rules =
        List.map
          (fun f -> Yojson.Safe.Util.(f |> member "rule" |> to_string))
          findings
      in
      let has rule =
        Alcotest.(check bool) ("finding " ^ rule) true (List.mem rule rules)
      in
      has "missing_skill_file";
      has "frontmatter_name_mismatch";
      has "missing_frontmatter_name";
      has "missing_frontmatter_description";
      has "forbidden_em_dash";
      has "forbidden_legacy_token";
      has "disallowed_ignore_tag";
      has "line_limit_exceeded";
      has "missing_ocaml_snippet";
      Alcotest.(check bool)
        "min_snippets satisfied" false
        (List.mem "min_snippets" rules);
      Alcotest.(check bool)
        "skills:check human lines" true
        (match lines with _ :: _ -> true | [] -> false);

      (* Missing docs directory is reported deterministically. *)
      let code_missing, env_missing, _ =
        Camavel_cli.Cmd_skills.run_skills_check ~root_override:tmp
          ~include_docs:true
          ~docs_dir:(Filename.concat tmp "does-not-exist")
          ~min_doc_snippets:0 ~min_doc_compile_fail:0 ~json:true ()
      in
      Alcotest.(check int)
        "missing docs dir exits 1" 1
        (Camavel_cli.Exit_code.to_int code_missing);
      let missing_rules =
        Yojson.Safe.Util.(
          env_missing.data |> member "findings" |> to_list
          |> List.map (fun f -> f |> member "rule" |> to_string))
      in
      Alcotest.(check bool)
        "missing_docs_dir reported" true
        (List.mem "missing_docs_dir" missing_rules);

      (* Unknown project root exits 2 with project_not_found. *)
      let code_noproj, env_noproj, _ =
        Camavel_cli.Cmd_skills.run_skills_check
          ~root_override:
            (Filename.concat
               (Filename.get_temp_dir_name ())
               ("camavel_no_project_" ^ string_of_int (Unix.getpid ())))
          ~json:true ()
      in
      Alcotest.(check int)
        "missing project exits 2" 2
        (Camavel_cli.Exit_code.to_int code_noproj);
      Alcotest.(check bool) "missing project ok=false" false env_noproj.ok)

let test_new_vendor_setup () =
  with_cli_temp_dir "camavel_new_vendor" (fun tmp ->
      let fw = Filename.concat tmp "framework" in
      write_cli_file
        (Filename.concat fw "dune-project")
        "(lang dune 3.25)\n(name camavel)\n";
      write_cli_file
        (Filename.concat fw "packages/camavel/dune")
        "(library (name camavel))\n";
      let target = Filename.concat tmp "app" in
      (match
         Camavel_cli.Cmd_new.setup_framework_vendor ~target_dir:target
           ~framework_path:fw
       with
      | Error msg -> Alcotest.fail ("vendor setup failed: " ^ msg)
      | Ok () -> ());
      let vendor = Filename.concat target "vendor/camavel" in
      Alcotest.(check bool)
        "vendor dune written" true
        (Sys.file_exists (Filename.concat vendor "dune"));
      Alcotest.(check bool)
        "vendor dune-project linked" true
        (try Sys.file_exists (Filename.concat vendor "dune-project")
         with _ -> false);
      Alcotest.(check bool)
        "vendor packages linked" true
        (try Sys.file_exists (Filename.concat vendor "packages")
         with _ -> false);
      (match
         Camavel_cli.Cmd_new.setup_framework_vendor
           ~target_dir:(Filename.concat tmp "missing-app")
           ~framework_path:(Filename.concat tmp "missing-framework")
       with
      | Error _ -> ()
      | Ok () -> Alcotest.fail "missing framework path accepted");
      (match
         Camavel_cli.Cmd_new.setup_framework_vendor ~target_dir:fw
           ~framework_path:fw
       with
      | Error _ -> ()
      | Ok () -> Alcotest.fail "framework path as target accepted");
      let generated = Filename.concat tmp "generated" in
      let opts : Camavel_cli.Cmd_new.options =
        {
          target_dir = generated;
          package_name = None;
          db = Camavel_cli.Cmd_new.Sqlite;
          melange = false;
          react = false;
          minimal = true;
          framework_path = Some fw;
          force = false;
          json = true;
        }
      in
      let code, env, lines = Camavel_cli.Cmd_new.run_new opts in
      if Camavel_cli.Exit_code.to_int code <> 0 then
        Alcotest.fail
          (Printf.sprintf "new with vendor exit %d: %s"
             (Camavel_cli.Exit_code.to_int code)
             (String.concat " | " lines));
      Alcotest.(check bool) "new with vendor ok" true env.ok;
      Alcotest.(check bool)
        "new with vendor writes vendor dir" true
        (Sys.file_exists (Filename.concat generated "vendor/camavel/dune")))

let test_new_scaffold_profiles () =
  with_cli_temp_dir "camavel_new_profiles" (fun tmp ->
      let base target : Camavel_cli.Cmd_new.options =
        {
          target_dir = target;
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
      let run ?(mutate = fun o -> o) target =
        Camavel_cli.Cmd_new.run_new (mutate (base target))
      in
      let created env =
        Yojson.Safe.Util.(
          env.Camavel_cli.Cli_json.data |> member "createdFiles" |> to_list
          |> List.map to_string)
      in
      let check_profile label mutate expected_file =
        let target = Filename.concat tmp label in
        let code, env, lines = run ~mutate target in
        if Camavel_cli.Exit_code.to_int code <> 0 then
          Alcotest.fail
            (Printf.sprintf "%s scaffold exit %d: %s" label
               (Camavel_cli.Exit_code.to_int code)
               (String.concat " | " lines));
        Alcotest.(check bool) (label ^ " ok") true env.ok;
        Alcotest.(check bool) (label ^ " created files") true (created env <> []);
        Alcotest.(check bool)
          (label ^ " contains " ^ expected_file)
          true
          (List.mem expected_file (created env));
        Alcotest.(check bool)
          (label ^ " dune-project written")
          true
          (Sys.file_exists (Filename.concat target "dune-project"))
      in
      check_profile "vue" (fun o -> o) "resources/js/app.ts";
      check_profile "minimal"
        (fun o -> { o with minimal = true })
        "app/application.ml";
      check_profile "react"
        (fun o -> { o with react = true })
        "resources/js/app.tsx";
      check_profile "melange"
        (fun o -> { o with melange = true })
        "resources/js/app.js";
      check_profile "postgres"
        (fun o -> { o with db = Camavel_cli.Cmd_new.Postgres })
        "app/application.ml";
      check_profile "named"
        (fun o -> { o with package_name = Some "acme-blog" })
        "dune-project";
      let code_conflict, _, _ =
        run
          ~mutate:(fun o -> { o with react = true; melange = true })
          (Filename.concat tmp "conflict")
      in
      Alcotest.(check int)
        "react and melange conflict exit 2" 2
        (Camavel_cli.Exit_code.to_int code_conflict);
      let code_empty, _, _ = run "" in
      Alcotest.(check int)
        "empty target exit 2" 2
        (Camavel_cli.Exit_code.to_int code_empty);
      let code_bad_pkg, _, _ =
        run
          ~mutate:(fun o -> { o with package_name = Some "../bad" })
          (Filename.concat tmp "badpkg")
      in
      Alcotest.(check int)
        "invalid package slug exit 2" 2
        (Camavel_cli.Exit_code.to_int code_bad_pkg);
      let existing = Filename.concat tmp "existing" in
      write_cli_file (Filename.concat existing "keep.txt") "keep";
      let code_existing, _, _ = run existing in
      Alcotest.(check int)
        "existing non-empty target exit 1" 1
        (Camavel_cli.Exit_code.to_int code_existing);
      let code_force, env_force, _ =
        run ~mutate:(fun o -> { o with force = true }) existing
      in
      Alcotest.(check int)
        "force overwrites existing target exit 0" 0
        (Camavel_cli.Exit_code.to_int code_force);
      Alcotest.(check bool) "force result ok" true env_force.ok)

let test_skills_tsx_and_mlx_compilation () =
  with_cli_temp_dir "camavel_skills_tsx" (fun tmp ->
      write_cli_file
        (Filename.concat tmp "dune-project")
        "(lang dune 3.25)\n(name acme_blog)\n";
      write_cli_file
        (Filename.concat tmp "app/dune")
        "(library (name acme_blog_app))\n";
      write_cli_file
        (Filename.concat tmp "bin/dune")
        "(executable (name main))\n";
      let skills_dir = Filename.concat tmp ".agents/skills" in
      let write_skill name body =
        write_cli_file
          (Filename.concat skills_dir (Filename.concat name "SKILL.md"))
          (Printf.sprintf
             "---\n\
              name: %s\n\
              description: Test.\n\
              ---\n\n\
              ```ocaml\n\
              let x = 1\n\
              ```\n\n\
              %s\n"
             name body)
      in
      List.iter
        (fun name -> write_skill name "")
        [
          "env-and-tx";
          "contracts-and-ts";
          "migrations-and-schema";
          "models-and-queries";
          "routes-and-pages";
          "testing-and-cli";
        ];
      write_skill "contracts-and-ts" "```tsx\nconst n: number = 1;\n```";
      write_skill "models-and-queries" "```mlx\nlet view = 1;\n```";
      let bin = Filename.concat tmp "fake-bin" in
      Unix.mkdir bin 0o755;
      let write_exe name content =
        let path = Filename.concat bin name in
        write_cli_file path content;
        Unix.chmod path 0o755
      in
      write_exe "ocamlc.opt" "#!/bin/sh\nexit 0\n";
      write_exe "mlx-pp" "#!/bin/sh\ncat <<'EOF'\nlet view = 1\nEOF\n";
      write_exe "melc"
        "#!/bin/sh\n\
         if [ \"$CAMAVEL_FAKE_MELC_FAIL\" = \"1\" ]; then\n\
        \  echo 'Error: This expression has type string but an expression was \
         expected of type int' >&2\n\
        \  exit 2\n\
         fi\n\
         exit 0\n";
      let tsc_dir = Filename.concat tmp "node_modules/.bin" in
      Unix.mkdir (Filename.concat tmp "node_modules") 0o755;
      Unix.mkdir tsc_dir 0o755;
      Unix.mkdir (Filename.concat tmp "node_modules/@inertiajs") 0o755;
      Unix.mkdir (Filename.concat tmp "node_modules/@inertiajs/react") 0o755;
      let tsc = Filename.concat tsc_dir "tsc" in
      write_cli_file tsc
        "#!/bin/sh\n\
         if [ \"$CAMAVEL_FAKE_TSC_FAIL\" = \"1\" ]; then\n\
        \  for f in \"$(dirname \"$2\")\"/snippet_*.tsx \"$(dirname \
         \"$2\")\"/snippet_*.ml; do\n\
        \    if [ -f \"$f\" ]; then\n\
        \      echo \"$(basename \"$f\")(2,1): error TS2322: Type 'string' is \
         not assignable to type 'number'.\"\n\
        \      exit 2\n\
        \    fi\n\
        \  done\n\
         fi\n\
         exit 0\n";
      Unix.chmod tsc 0o755;
      let old_path = Option.value (Sys.getenv_opt "PATH") ~default:"" in
      Unix.putenv "PATH" (bin ^ ":" ^ old_path);
      Fun.protect
        ~finally:(fun () ->
          Unix.putenv "PATH" old_path;
          Unix.putenv "CAMAVEL_FAKE_TSC_FAIL" "";
          Unix.putenv "CAMAVEL_FAKE_MELC_FAIL" "")
        (fun () ->
          let _, env_no_melange, _ =
            Camavel_cli.Cmd_skills.run_skills_check ~root_override:tmp
              ~json:true ()
          in
          Alcotest.(check int)
            "mlx snippets are skipped without a Melange frontend" 0
            (json_int env_no_melange.data "mlxSnippetsChecked");
          Unix.mkdir (Filename.concat tmp "frontend") 0o755;
          write_cli_file (Filename.concat tmp "frontend/dune") "";
          let code, env, lines =
            Camavel_cli.Cmd_skills.run_skills_check ~root_override:tmp
              ~json:true ()
          in
          if Camavel_cli.Exit_code.to_int code <> 0 then
            Alcotest.fail
              (Printf.sprintf "skills tsx/mlx exit %d: %s"
                 (Camavel_cli.Exit_code.to_int code)
                 (String.concat " | " lines));
          Alcotest.(check bool) "skills tsx/mlx ok" true env.ok;
          Alcotest.(check int)
            "one tsx snippet checked" 1
            (json_int env.data "tsxSnippetsChecked");
          Alcotest.(check int)
            "one mlx snippet checked" 1
            (json_int env.data "mlxSnippetsChecked");
          Unix.putenv "CAMAVEL_FAKE_TSC_FAIL" "1";
          let code_tsx, env_tsx, _ =
            Camavel_cli.Cmd_skills.run_skills_check ~root_override:tmp
              ~json:true ()
          in
          Alcotest.(check int)
            "tsx failure exit 1" 1
            (Camavel_cli.Exit_code.to_int code_tsx);
          let rules =
            Yojson.Safe.Util.(
              env_tsx.data |> member "findings" |> to_list
              |> List.map (fun f -> f |> member "rule" |> to_string))
          in
          Alcotest.(check bool)
            "tsx_typecheck_failed reported" true
            (List.mem "tsx_typecheck_failed" rules);
          Unix.putenv "CAMAVEL_FAKE_TSC_FAIL" "";
          Unix.putenv "CAMAVEL_FAKE_MELC_FAIL" "1";
          let code_mlx, env_mlx, _ =
            Camavel_cli.Cmd_skills.run_skills_check ~root_override:tmp
              ~json:true ()
          in
          Alcotest.(check int)
            "mlx failure exit 1" 1
            (Camavel_cli.Exit_code.to_int code_mlx);
          let mlx_rules =
            Yojson.Safe.Util.(
              env_mlx.data |> member "findings" |> to_list
              |> List.map (fun f -> f |> member "rule" |> to_string))
          in
          Alcotest.(check bool)
            "mlx_typecheck_failed reported" true
            (List.mem "mlx_typecheck_failed" mlx_rules)))

let test_queue_work_flag_validation () =
  let reg = Camavel_cli.Subcommand_registry.create_default () in
  let run argv =
    Camavel_cli.Cli_runner.run ~registry:reg ~argv:(Array.of_list argv) ()
  in
  let cases =
    [
      [ "camavel"; "queue:work"; "--queues"; "" ];
      [ "camavel"; "queue:work"; "--queues"; "Bad Queue" ];
      [ "camavel"; "queue:work"; "--concurrency"; "0" ];
      [ "camavel"; "queue:work"; "--max-jobs"; "0" ];
      [ "camavel"; "queue:work"; "--poll-interval-ms"; "1" ];
      [ "camavel"; "queue:work"; "--lease-s"; "0" ];
      [ "camavel"; "queue:work"; "--drain-timeout-s"; "0" ];
      [ "camavel"; "queue:work"; "--ready-file"; "" ];
      [ "camavel"; "queue:work"; "--database-url"; "mysql://x/y" ];
      [
        "camavel"; "queue:work"; "--app-bin"; "/definitely/missing/camavel-app";
      ];
    ]
  in
  List.iter
    (fun argv ->
      Alcotest.(check int)
        ("queue:work invalid flags exit 2: " ^ String.concat " " (List.tl argv))
        2 (run argv))
    cases

let test_migration_cli_error_paths () =
  with_cli_temp_dir "camavel_mig_errors" (fun tmp ->
      let run args =
        Camavel_cli.Cli_runner.run
          ~registry:(Camavel_cli.Cli_runner.default_registry ())
          ~argv:(Array.of_list ("camavel" :: args))
          ()
      in
      let missing = Filename.concat tmp "missing-migrations" in
      let db = "sqlite3://" ^ Filename.concat tmp "db.sqlite3" in
      List.iter
        (fun (label, args) ->
          Alcotest.(check int) ("migration " ^ label ^ " exit 2") 2 (run args))
        [
          ( "migrate missing dir",
            [
              "migrate";
              "--migrations-dir";
              missing;
              "--database-url";
              db;
              "--json";
            ] );
          ( "status missing dir",
            [
              "migrate:status";
              "--migrations-dir";
              missing;
              "--database-url";
              db;
              "--json";
            ] );
          ( "pretend missing dir",
            [
              "migrate:pretend";
              "--migrations-dir";
              missing;
              "--database-url";
              db;
              "--json";
            ] );
          ( "drift missing dir",
            [
              "migrate:check-drift";
              "--migrations-dir";
              missing;
              "--database-url";
              db;
              "--json";
            ] );
        ];
      Alcotest.(check int)
        "migrate invalid url exit 3" 3
        (run
           [
             "migrate";
             "--migrations-dir";
             Filename.concat tmp "migs";
             "--database-url";
             "mysql://x/y";
             "--json";
           ]);
      Alcotest.(check int)
        "make:migration invalid name exit 2" 2
        (run [ "make:migration"; "../bad"; "--migrations-dir"; tmp; "--json" ]))

let test_workflow_cli_list_inspect_retry_cancel () =
  Camavel_test.Db_harness.skip_unless_sqlite_returning ();
  with_cli_temp_dir "camavel_workflow_cli" (fun tmp ->
      let starter =
        match
          List.find_opt Sys.file_exists
            [
              "../../../starter/database/migrations";
              "starter/database/migrations";
            ]
        with
        | Some d -> d
        | None -> Alcotest.fail "Could not locate starter migrations"
      in
      let migs = Filename.concat tmp "migrations" in
      Array.iter
        (fun name ->
          let src = Filename.concat starter name in
          if not (Sys.is_directory src) then
            write_cli_file
              (Filename.concat migs name)
              (In_channel.with_open_bin src In_channel.input_all))
        (Sys.readdir starter);
      (match
         Camavel_db.Workflow_store.Migration.write_to_dir ~migrations_dir:migs
           ()
       with
      | Ok _ -> ()
      | Error msg -> Alcotest.fail ("workflow migration write failed: " ^ msg));
      let db = "sqlite3://" ^ Filename.concat tmp "workflow.sqlite3" in
      let run args =
        Camavel_cli.Cli_runner.run
          ~registry:(Camavel_cli.Cli_runner.default_registry ())
          ~argv:(Array.of_list ("camavel" :: args))
          ()
      in
      let run_json args =
        let rc, out = capture_stdout (fun () -> run (args @ [ "--json" ])) in
        (rc, Yojson.Safe.from_string out)
      in
      let rc_mig =
        let rc, _ =
          run_json [ "migrate"; "--migrations-dir"; migs; "--database-url"; db ]
        in
        rc
      in
      Alcotest.(check int) "workflow cli migrate exit 0" 0 rc_mig;
      let module Wf = Camavel.Workflow in
      let module Ws = Camavel_db.Workflow_store in
      let module Tx = Camavel_db.Tx in
      let spec =
        Wf.define ~name:"cli.demo" ~version:1 ~input:Wf.Codec.unit
          ~output:Wf.Codec.string
          ~run:(fun _ () -> "ok")
          ()
      in
      let uri = Uri.of_string db in
      let with_pool fn =
        Eio_main.run @@ fun stdenv ->
        Eio.Switch.run @@ fun sw ->
        Camavel_db.Pool.with_pool ~sw ~clock:stdenv#clock
          ~stdenv:(stdenv :> Eio_unix.Stdenv.base)
          ~config:(Camavel_db.Pool.default_config uri)
          fn
      in
      let start key =
        with_pool @@ fun pool ->
        Result.get_ok
          (Tx.transaction pool (fun tx ->
               match Wf.start tx spec ~idempotency_key:key () with
               | Ok (Wf.Started r | Wf.Already_started r) -> Ok r.id
               | Error msg -> Error msg))
      in
      let run_id = start "cli-run-1" in
      let failed_id = start "cli-run-2" in
      with_pool @@ fun pool ->
      Result.get_ok
        (Tx.transaction pool (fun tx ->
             let now = Ptime_clock.now () in
             ignore
               (Ws.upsert_step_started_tx tx ~run_id ~step_key:"one"
                  ~step_kind:Ws.Step_run ~max_attempts:3 ~has_compensation:true
                  ~now);
             ignore
               (Ws.complete_step_tx tx ~run_id ~step_key:"one"
                  ~output_json:{|"done"|} ~now);
             ignore
               (Ws.record_event_tx tx ~run_id ~event_name:"approved"
                  ~idempotency_key:(Some "evt-1") ~payload_json:{|{"ok":true}|});
             Ws.mark_run_terminal_tx tx ~run_id:failed_id ~status:`Failed
               ~error:(Some "boom") ~now;
             Ok ()));
      let rc_list, list = run_json [ "workflow:list"; "--database-url"; db ] in
      Alcotest.(check int) "workflow:list exit 0" 0 rc_list;
      Alcotest.(check int)
        "workflow:list count" 2
        (json_int (json_member list "data") "count");
      let rc_filter, filtered =
        run_json
          [ "workflow:list"; "--database-url"; db; "--workflow"; "cli.demo" ]
      in
      Alcotest.(check int) "workflow:list workflow filter exit 0" 0 rc_filter;
      Alcotest.(check int)
        "workflow:list workflow filter count" 2
        (json_int (json_member filtered "data") "count");
      let rc_failed, failed =
        run_json [ "workflow:list"; "--database-url"; db; "--status"; "failed" ]
      in
      Alcotest.(check int) "workflow:list failed exit 0" 0 rc_failed;
      Alcotest.(check int)
        "workflow:list failed count" 1
        (json_int (json_member failed "data") "count");
      let rc_bad_status, _ =
        run_json
          [ "workflow:list"; "--database-url"; db; "--status"; "nonsense" ]
      in
      Alcotest.(check int) "workflow:list bad status exit 2" 2 rc_bad_status;
      let rc_bad_limit, _ =
        run_json [ "workflow:list"; "--database-url"; db; "--limit"; "0" ]
      in
      Alcotest.(check int) "workflow:list bad limit exit 2" 2 rc_bad_limit;
      let rc_inspect, inspect =
        run_json [ "workflow:inspect"; run_id; "--database-url"; db ]
      in
      Alcotest.(check int) "workflow:inspect exit 0" 0 rc_inspect;
      Alcotest.(check string)
        "workflow:inspect run id" run_id
        (json_string (json_member (json_member inspect "data") "run") "id");
      Alcotest.(check int)
        "workflow:inspect steps" 1
        (List.length
           Yojson.Safe.Util.(
             json_member inspect "data" |> member "steps" |> to_list));
      Alcotest.(check int)
        "workflow:inspect events" 1
        (List.length
           Yojson.Safe.Util.(
             json_member inspect "data" |> member "events" |> to_list));
      let rc_missing, _ =
        run_json [ "workflow:inspect"; "missing"; "--database-url"; db ]
      in
      Alcotest.(check int) "workflow:inspect missing exit 1" 1 rc_missing;
      let rc_cancel, cancel =
        run_json
          [
            "workflow:cancel";
            run_id;
            "--database-url";
            db;
            "--reason";
            "operator";
          ]
      in
      Alcotest.(check int) "workflow:cancel exit 0" 0 rc_cancel;
      Alcotest.(check string)
        "workflow:cancel run id" run_id
        (json_string (json_member cancel "data") "runId");
      let rc_cancel_missing, _ =
        run_json [ "workflow:cancel"; "missing"; "--database-url"; db ]
      in
      Alcotest.(check int) "workflow:cancel missing exit 1" 1 rc_cancel_missing;
      let rc_retry, retry =
        run_json [ "workflow:retry"; failed_id; "--database-url"; db ]
      in
      Alcotest.(check int) "workflow:retry exit 0" 0 rc_retry;
      Alcotest.(check string)
        "workflow:retry run id" failed_id
        (json_string (json_member retry "data") "runId");
      let rc_retry_again, _ =
        run_json [ "workflow:retry"; failed_id; "--database-url"; db ]
      in
      Alcotest.(check int) "workflow:retry settled run exit 1" 1 rc_retry_again;
      let rc_retry_missing, _ =
        run_json [ "workflow:retry"; "missing"; "--database-url"; db ]
      in
      Alcotest.(check int) "workflow:retry missing exit 1" 1 rc_retry_missing)

let test_config_check_cli () =
  with_cli_temp_dir "camavel_config_check_cli" (fun tmp ->
      let public_dir = Filename.concat tmp "public" in
      write_cli_file
        (Filename.concat public_dir "build/.vite/manifest.json")
        {|{"resources/js/app.ts":{"file":"assets/app-abc123.js","css":["assets/app-abc123.css"],"isEntry":true}}|};
      write_cli_file
        (Filename.concat public_dir "build/assets/app-abc123.js")
        "console.log('camavel');\n";
      write_cli_file
        (Filename.concat public_dir "build/assets/app-abc123.css")
        "body { margin: 0; }\n";
      let empty_dotenv = Filename.concat tmp "empty.env" in
      write_cli_file empty_dotenv "";
      let bad_dotenv = Filename.concat tmp "bad.env" in
      write_cli_file bad_dotenv "NOT A VALID LINE\n";
      let app_key =
        "a1b2c3d4e5f60718293a4b5c6d7e8f90a1b2c3d4e5f60718293a4b5c6d7e8f90"
      in
      let base =
        [
          ("APP_ENV", "production");
          ("APP_NAME", "CamavelProd");
          ("APP_URL", "https://publish.example.com");
          ("APP_KEY", app_key);
          ( "DATABASE_URL",
            "postgresql://camavel:SuperSecretDbPass99@postgres:5432/camavel" );
          ("PUBLIC_DIR", public_dir);
          ("TRUSTED_PROXIES", "172.28.0.0/24");
          ("SESSION_DRIVER", "database");
          ("MAIL_DRIVER", "smtp");
          ("SECURE_COOKIES", "true");
        ]
      in
      let env_of pairs key = List.assoc_opt key pairs in
      let evaluate ?env_override ?dotenv_path ?public_dir pairs =
        Camavel_cli.Cmd_config_check.evaluate_from_env ?env_override
          ?dotenv_path ?public_dir ~process_env:(env_of pairs) ()
      in
      let code, env, lines =
        evaluate ~dotenv_path:empty_dotenv ~public_dir base
      in
      if Camavel_cli.Exit_code.to_int code <> 0 then
        Alcotest.fail
          (Printf.sprintf "config:check valid exit %d: %s"
             (Camavel_cli.Exit_code.to_int code)
             (String.concat " | " lines));
      Alcotest.(check bool) "config:check valid ok" true env.ok;
      Alcotest.(check bool)
        "config:check human header" true
        (match lines with
        | l :: _ -> contains_sub l "env=production" && contains_sub l "ok=true"
        | [] -> false);
      let code_env, env_env, _ = evaluate ~env_override:"staging" [] in
      Alcotest.(check int)
        "config:check invalid env exit 2" 2
        (Camavel_cli.Exit_code.to_int code_env);
      Alcotest.(check bool) "config:check invalid env ok=false" false env_env.ok;
      let code_tls, _, _ =
        Camavel_cli.Cmd_config_check.evaluate_from_env ~tls_min_days:(-1)
          ~process_env:(env_of base) ()
      in
      Alcotest.(check int)
        "config:check negative tls days exit 2" 2
        (Camavel_cli.Exit_code.to_int code_tls);
      let no_key = List.remove_assoc "APP_KEY" base in
      let code_key, env_key, _ = evaluate ~dotenv_path:empty_dotenv no_key in
      Alcotest.(check int)
        "config:check missing key exit 3" 3
        (Camavel_cli.Exit_code.to_int code_key);
      Alcotest.(check bool) "config:check missing key ok=false" false env_key.ok;
      let code_dotenv, _, _ =
        evaluate ~dotenv_path:(Filename.concat tmp "missing.env") base
      in
      Alcotest.(check int)
        "config:check missing dotenv exit 3" 3
        (Camavel_cli.Exit_code.to_int code_dotenv);
      let code_bad_dotenv, _, _ = evaluate ~dotenv_path:bad_dotenv base in
      Alcotest.(check int)
        "config:check bad dotenv exit 3" 3
        (Camavel_cli.Exit_code.to_int code_bad_dotenv);
      let no_manifest = Filename.concat tmp "no-manifest" in
      write_cli_file (Filename.concat no_manifest "index.html") "ok";
      let code_manifest, env_manifest, _ =
        evaluate ~dotenv_path:empty_dotenv ~public_dir:no_manifest base
      in
      Alcotest.(check int)
        "config:check missing manifest exit 3" 3
        (Camavel_cli.Exit_code.to_int code_manifest);
      Alcotest.(check bool)
        "config:check missing manifest ok=false" false env_manifest.ok)

let test_migration_cli_success_paths () =
  with_cli_temp_dir "camavel_mig_success" (fun tmp ->
      let migs = Filename.concat tmp "db/migrations" in
      write_cli_file
        (Filename.concat migs "0001_create_widgets.sql")
        "CREATE TABLE widgets (id INTEGER PRIMARY KEY, name TEXT NOT NULL);\n";
      let db = "sqlite3://" ^ Filename.concat tmp "app.sqlite3" in
      let run args =
        Camavel_cli.Cli_runner.run
          ~registry:(Camavel_cli.Cli_runner.default_registry ())
          ~argv:(Array.of_list ("camavel" :: args))
          ()
      in
      let run_json args =
        let rc, out = capture_stdout (fun () -> run (args @ [ "--json" ])) in
        (rc, Yojson.Safe.from_string out)
      in
      let rc_mig, mig =
        run_json [ "migrate"; "--migrations-dir"; migs; "--database-url"; db ]
      in
      Alcotest.(check int) "migrate success exit 0" 0 rc_mig;
      Alcotest.(check int)
        "migrate applied count" 1
        (json_int (json_member mig "data") "appliedCount");
      let rc_status, status =
        run_json
          [ "migrate:status"; "--migrations-dir"; migs; "--database-url"; db ]
      in
      Alcotest.(check int) "status success exit 0" 0 rc_status;
      Alcotest.(check int)
        "status applied count" 1
        (json_int (json_member status "data") "appliedCount");
      Alcotest.(check int)
        "status pending count" 0
        (json_int (json_member status "data") "pendingCount");
      let rc_pretend, pretend =
        run_json
          [ "migrate:pretend"; "--migrations-dir"; migs; "--dialect"; "sqlite" ]
      in
      Alcotest.(check int) "pretend success exit 0" 0 rc_pretend;
      Alcotest.(check int)
        "pretend migration count" 1
        (json_int (json_member pretend "data") "migrationCount");
      Alcotest.(check int)
        "pretend statement count" 1
        (json_int (json_member pretend "data") "statementCount");
      let rc_pending, pending =
        run_json
          [
            "migrate:pretend";
            "--migrations-dir";
            migs;
            "--database-url";
            db;
            "--only-pending";
          ]
      in
      Alcotest.(check int) "pretend only pending exit 0" 0 rc_pending;
      Alcotest.(check int)
        "pretend only pending empty" 0
        (json_int (json_member pending "data") "migrationCount");
      write_cli_file
        (Filename.concat migs "0002_add_widget_color.sql")
        "ALTER TABLE widgets ADD COLUMN color TEXT;\n";
      let rc_status2, status2 =
        run_json
          [ "migrate:status"; "--migrations-dir"; migs; "--database-url"; db ]
      in
      Alcotest.(check int) "status with pending exit 0" 0 rc_status2;
      Alcotest.(check int)
        "status pending count one" 1
        (json_int (json_member status2 "data") "pendingCount");
      let rc_pending2, pending2 =
        run_json
          [
            "migrate:pretend";
            "--migrations-dir";
            migs;
            "--database-url";
            db;
            "--only-pending";
          ]
      in
      Alcotest.(check int) "pretend pending exit 0" 0 rc_pending2;
      Alcotest.(check int)
        "pretend pending one" 1
        (json_int (json_member pending2 "data") "migrationCount");
      let rc_mig2, mig2 =
        run_json [ "migrate"; "--migrations-dir"; migs; "--database-url"; db ]
      in
      Alcotest.(check int) "migrate second exit 0" 0 rc_mig2;
      Alcotest.(check int)
        "migrate second applied count" 1
        (json_int (json_member mig2 "data") "appliedCount");
      let rc_drift, drift =
        run_json
          [
            "migrate:check-drift";
            "--migrations-dir";
            migs;
            "--database-url";
            db;
          ]
      in
      Alcotest.(check int) "drift check exit 0" 0 rc_drift;
      let diffs =
        Yojson.Safe.Util.(drift |> member "data" |> member "diffs" |> to_list)
      in
      Alcotest.(check int) "drift check no diffs" 0 (List.length diffs);
      Alcotest.(check int)
        "resolve flags conflict exit 2" 2
        (run
           [
             "migrate";
             "--migrations-dir";
             migs;
             "--database-url";
             db;
             "--resolve-failed-nontx";
             "0002";
             "--mark-applied";
             "--delete-record";
             "--json";
           ]);
      Alcotest.(check int)
        "resolve flags without version exit 2" 2
        (run
           [
             "migrate";
             "--migrations-dir";
             migs;
             "--database-url";
             db;
             "--mark-applied";
             "--json";
           ]))

let test_migration_resolve_failed_nontx_sqlite () =
  with_cli_temp_dir "camavel_mig_nontx" (fun tmp ->
      let migs = Filename.concat tmp "migrations" in
      write_cli_file
        (Filename.concat migs "0001_fail_nontx.sql")
        "-- camavel: transaction=false\n\
         CREATE TABLE partial_ok (id INTEGER);\n\
         THIS IS NOT SQL;\n";
      let run args =
        Camavel_cli.Cli_runner.run
          ~registry:(Camavel_cli.Cli_runner.default_registry ())
          ~argv:(Array.of_list ("camavel" :: args))
          ()
      in
      let run_json args =
        let rc, out = capture_stdout (fun () -> run (args @ [ "--json" ])) in
        (rc, Yojson.Safe.from_string out)
      in
      let migrate db =
        run_json [ "migrate"; "--migrations-dir"; migs; "--database-url"; db ]
      in
      let status db =
        run_json
          [ "migrate:status"; "--migrations-dir"; migs; "--database-url"; db ]
      in
      let db_mark = "sqlite3://" ^ Filename.concat tmp "mark.sqlite3" in
      let rc_fail, _ = migrate db_mark in
      Alcotest.(check int) "nontx failure exit 4" 4 rc_fail;
      let rc_blocked, _ = status db_mark in
      Alcotest.(check int) "nontx status blocked exit 4" 4 rc_blocked;
      let rc_mark, mark =
        run_json
          [
            "migrate";
            "--migrations-dir";
            migs;
            "--database-url";
            db_mark;
            "--resolve-failed-nontx";
            "0001";
            "--mark-applied";
          ]
      in
      Alcotest.(check int) "mark applied exit 0" 0 rc_mark;
      Alcotest.(check string)
        "mark applied action" "mark_applied"
        (json_string (json_member mark "data") "action");
      let rc_after_mark, after_mark = status db_mark in
      Alcotest.(check int) "status after mark exit 0" 0 rc_after_mark;
      Alcotest.(check int)
        "status after mark applied" 1
        (json_int (json_member after_mark "data") "appliedCount");
      let db_delete = "sqlite3://" ^ Filename.concat tmp "delete.sqlite3" in
      let rc_fail2, _ = migrate db_delete in
      Alcotest.(check int) "nontx second failure exit 4" 4 rc_fail2;
      let rc_delete, deleted =
        run_json
          [
            "migrate";
            "--migrations-dir";
            migs;
            "--database-url";
            db_delete;
            "--resolve-failed-nontx";
            "0001";
            "--delete-record";
          ]
      in
      Alcotest.(check int) "delete record exit 0" 0 rc_delete;
      Alcotest.(check string)
        "delete record action" "delete_record"
        (json_string (json_member deleted "data") "action");
      let rc_after_delete, after_delete = status db_delete in
      Alcotest.(check int) "status after delete exit 0" 0 rc_after_delete;
      Alcotest.(check int)
        "status after delete pending" 1
        (json_int (json_member after_delete "data") "pendingCount");
      let rc_missing, _ =
        run_json
          [
            "migrate";
            "--migrations-dir";
            migs;
            "--database-url";
            db_delete;
            "--resolve-failed-nontx";
            "0099";
            "--mark-applied";
          ]
      in
      Alcotest.(check int) "resolve missing version exit 4" 4 rc_missing)

let test_queue_retry_flag_validation () =
  let run args =
    Camavel_cli.Cli_runner.run
      ~registry:(Camavel_cli.Cli_runner.default_registry ())
      ~argv:(Array.of_list ("camavel" :: args))
      ()
  in
  let db = "sqlite3:///tmp/camavel_queue_retry_flags.sqlite3" in
  List.iter
    (fun (label, args) ->
      Alcotest.(check int)
        ("queue retry " ^ label ^ " exit 2")
        2
        (run (args @ [ "--database-url"; db; "--json" ])))
    [
      ("missing selector", [ "queue:retry" ]);
      ("id and all", [ "queue:retry"; "1"; "--all" ]);
      ("invalid id", [ "queue:retry"; "abc" ]);
      ("zero id", [ "queue:retry"; "0" ]);
      ("bad queue", [ "queue:retry"; "--all"; "--queue"; "Bad Queue" ]);
      ("bad max attempts", [ "queue:retry"; "--all"; "--max-attempts"; "0" ]);
    ];
  List.iter
    (fun (label, args) ->
      Alcotest.(check int)
        ("queue failed " ^ label ^ " exit 2")
        2
        (run (args @ [ "--database-url"; db; "--json" ])))
    [
      ("bad queue", [ "queue:failed"; "--queue"; "Bad Queue" ]);
      ("zero limit", [ "queue:failed"; "--limit"; "0" ]);
    ]

let test_queue_failed_sqlite_inspection () =
  Camavel_test.Db_harness.skip_unless_sqlite_returning ();
  with_cli_temp_dir "camavel_queue_failed" (fun dir ->
      let path = Filename.concat dir "queue.sqlite3" in
      let stmts =
        [
          "CREATE TABLE jobs (id INTEGER PRIMARY KEY AUTOINCREMENT, queue TEXT \
           NOT NULL DEFAULT 'default', job_name TEXT NOT NULL, payload_version \
           INTEGER NOT NULL DEFAULT 1, payload TEXT NOT NULL, attempts INTEGER \
           NOT NULL DEFAULT 0, max_attempts INTEGER NOT NULL DEFAULT 5, \
           available_at TEXT NOT NULL DEFAULT '2026-06-01T12:00:00.000Z', \
           leased_until TEXT, leased_by TEXT, created_at TEXT NOT NULL DEFAULT \
           '2026-06-01T12:00:00.000Z')";
          "CREATE TABLE failed_jobs (id INTEGER PRIMARY KEY AUTOINCREMENT, \
           original_job_id INTEGER NOT NULL UNIQUE, queue TEXT NOT NULL, \
           job_name TEXT NOT NULL, payload_version INTEGER NOT NULL, payload \
           TEXT NOT NULL, last_error TEXT NOT NULL, failed_at TEXT NOT NULL \
           DEFAULT '2026-06-01T12:00:00.000Z')";
          "INSERT INTO failed_jobs (original_job_id, queue, job_name, \
           payload_version, payload, last_error) VALUES (1, 'mail', \
           'Auth.welcome', 1, '{}', 'smtp down')";
        ]
      in
      (match
         Camavel_db.Pool.Admin.sqlite_exec_statements ~file_path:path stmts
       with
      | Ok () -> ()
      | Error msg -> Alcotest.fail ("sqlite setup failed: " ^ msg));
      let db_url = "sqlite3://" ^ path in
      let run args =
        Camavel_cli.Cli_runner.run
          ~registry:(Camavel_cli.Cli_runner.default_registry ())
          ~argv:(Array.of_list ("camavel" :: args))
          ()
      in
      let code, out =
        capture_stdout (fun () ->
            run [ "queue:failed"; "--database-url"; db_url; "--json" ])
      in
      Alcotest.(check int) "queue:failed exit 0" 0 code;
      let env = Yojson.Safe.from_string (String.trim out) in
      Alcotest.(check bool)
        "queue:failed ok" true
        Yojson.Safe.Util.(env |> member "ok" |> to_bool);
      let rows =
        Yojson.Safe.Util.(
          env |> member "data" |> member "failedJobs" |> to_list)
      in
      Alcotest.(check int) "queue:failed rows" 1 (List.length rows);
      let row = List.hd rows in
      Alcotest.(check string)
        "queue:failed job name" "Auth.welcome"
        Yojson.Safe.Util.(row |> member "jobName" |> to_string);
      Alcotest.(check string)
        "queue:failed queue" "mail"
        Yojson.Safe.Util.(row |> member "queue" |> to_string);
      let code_other, out_other =
        capture_stdout (fun () ->
            run
              [
                "queue:failed";
                "--database-url";
                db_url;
                "--queue";
                "other";
                "--json";
              ])
      in
      Alcotest.(check int) "queue:failed filtered exit 0" 0 code_other;
      let env_other = Yojson.Safe.from_string (String.trim out_other) in
      Alcotest.(check int)
        "queue:failed filtered rows" 0
        Yojson.Safe.Util.(
          env_other |> member "data" |> member "failedJobs" |> to_list
          |> List.length);
      let code_retry, out_retry =
        capture_stdout (fun () ->
            run [ "queue:retry"; "1"; "--database-url"; db_url; "--json" ])
      in
      Alcotest.(check int) "queue:retry one exit 0" 0 code_retry;
      let env_retry = Yojson.Safe.from_string (String.trim out_retry) in
      Alcotest.(check bool)
        "queue:retry one ok" true
        Yojson.Safe.Util.(env_retry |> member "ok" |> to_bool);
      let _, out_missing =
        capture_stdout (fun () ->
            run [ "queue:retry"; "99"; "--database-url"; db_url; "--json" ])
      in
      let env_missing = Yojson.Safe.from_string (String.trim out_missing) in
      Alcotest.(check bool)
        "queue:retry missing fails" false
        Yojson.Safe.Util.(env_missing |> member "ok" |> to_bool);
      let code_all, out_all =
        capture_stdout (fun () ->
            run [ "queue:retry"; "--all"; "--database-url"; db_url; "--json" ])
      in
      Alcotest.(check int) "queue:retry empty all exit 0" 0 code_all;
      let env_all = Yojson.Safe.from_string (String.trim out_all) in
      Alcotest.(check int)
        "queue:retry empty all count" 0
        Yojson.Safe.Util.(
          env_all |> member "data" |> member "retriedCount" |> to_int);
      let code_empty, out_empty =
        capture_stdout (fun () ->
            run [ "queue:failed"; "--database-url"; db_url; "--json" ])
      in
      Alcotest.(check int) "queue:failed empty exit 0" 0 code_empty;
      let env_empty = Yojson.Safe.from_string (String.trim out_empty) in
      Alcotest.(check int)
        "queue:failed empty rows" 0
        Yojson.Safe.Util.(
          env_empty |> member "data" |> member "failedJobs" |> to_list
          |> List.length))

let test_migration_exit_code_mapping () =
  let module R = Camavel_migrations.Runner in
  let cases =
    [
      (R.Invalid_migration_dir "x", 2);
      (R.Invalid_database_url "x", 3);
      (R.Connection_failed "x", 4);
      ( R.Lock_timeout
          {
            dialect = Camavel_db.Dialect.Postgres;
            class_id = None;
            obj_id = None;
            schema = None;
            timeout_ms = 1;
          },
        4 );
      ( R.Checksum_mismatch
          { version = "1"; name = "n"; expected = "a"; actual = "b" },
        5 );
      ( R.Missing_applied_file
          { version = "1"; name = "n"; recorded_checksum = "a" },
        5 );
      (R.Resolution_failed { version = "1"; message = "m" }, 4);
    ]
  in
  List.iter
    (fun (err, expected) ->
      Alcotest.(check int)
        "runner error exit code" expected
        (Camavel_cli.Exit_code.to_int
           (Camavel_cli.Cmd_migrations.exit_code_of_runner_error err)))
    cases

let test_make_new_validation_edges () =
  let module M = Camavel_cli.Cmd_make in
  List.iter
    (fun (input, expected) ->
      Alcotest.(check string)
        ("pluralize " ^ input) expected (M.pluralize input))
    [
      ("man", "men");
      ("woman", "women");
      ("foot", "feet");
      ("tooth", "teeth");
      ("mouse", "mice");
      ("index", "indices");
      ("status", "statuses");
      ("bus", "buses");
      ("alias", "aliases");
      ("campus", "campuses");
      ("virus", "viruses");
      ("lens", "lenses");
      ("gas", "gases");
      ("canvas", "canvases");
      ("dish", "dishes");
      ("church", "churches");
      ("baby", "babies");
      ("category", "categories");
      ("day", "days");
      ("key", "keys");
      ("quiz", "quizzes");
      ("box", "boxes");
    ];
  List.iter
    (fun bad ->
      match M.validate_module_name bad with
      | Error _ -> ()
      | Ok _ -> Alcotest.fail ("module name accepted: " ^ bad))
    [
      "";
      "lowercase";
      "Match";
      "Module";
      "Bad-Dash";
      "A/B";
      "A\\B";
      "..";
      "A\000B";
      "type";
    ];
  (match M.validate_module_name "BlogPost" with
  | Ok _ -> ()
  | Error _ -> Alcotest.fail "valid module name rejected");
  let module N = Camavel_cli.Cmd_new in
  List.iter
    (fun good ->
      match N.validate_package_slug good with
      | Ok _ -> ()
      | Error msg -> Alcotest.fail ("valid slug rejected: " ^ msg))
    [ "ab"; "acme-blog"; "a-b"; String.make 63 'a' ];
  List.iter
    (fun bad ->
      match N.validate_package_slug bad with
      | Error _ -> ()
      | Ok _ -> Alcotest.fail ("invalid slug accepted: " ^ bad))
    [
      "";
      "a";
      String.make 64 'a';
      "Upper";
      "under_score";
      "trailing-";
      "-leading";
      "camavel";
      "camavel-blog";
      "match";
    ];
  let bad_target =
    Camavel_cli.Cmd_new.run_new
      {
        target_dir = "";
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
  let code, env, _ = bad_target in
  Alcotest.(check int)
    "empty target dir exit 2" 2
    (Camavel_cli.Exit_code.to_int code);
  Alcotest.(check bool) "empty target dir ok=false" false env.ok;
  with_cli_temp_dir "camavel_new_bad_framework" (fun tmp ->
      let code, env, _ =
        Camavel_cli.Cmd_new.run_new
          {
            target_dir = Filename.concat tmp "app";
            package_name = None;
            db = Camavel_cli.Cmd_new.Sqlite;
            melange = false;
            react = false;
            minimal = false;
            framework_path = Some (Filename.concat tmp "missing-framework");
            force = false;
            json = true;
          }
      in
      Alcotest.(check int)
        "missing framework path exit 2" 2
        (Camavel_cli.Exit_code.to_int code);
      Alcotest.(check bool) "missing framework path ok=false" false env.ok)

let test_worker_cli_flag_validation () =
  let build_registry (_ : Camavel.Env.t) = Camavel_db.Jobs.Registry.create () in
  let run args =
    Camavel.Worker_cli.run_from_argv
      ~argv:(Array.of_list ("app" :: args))
      ~build_registry ()
  in
  let cases =
    [
      ("empty queues", [ "--queues"; "" ], 2);
      ("invalid queue", [ "--queues"; "Bad Queue" ], 2);
      ("zero concurrency", [ "--concurrency"; "0" ], 2);
      ("zero max jobs", [ "--max-jobs"; "0" ], 2);
      ("small poll interval", [ "--poll-interval-ms"; "1" ], 2);
      ("zero lease", [ "--lease-s"; "0" ], 2);
      ("negative drain", [ "--drain-timeout-s"; "-1" ], 2);
      ("empty worker id", [ "--worker-id"; "" ], 2);
      ("empty ready file", [ "--ready-file"; "" ], 2);
      ("unknown option", [ "--not-an-option" ], 2);
      ("missing value", [ "--queues" ], 2);
    ]
  in
  List.iter
    (fun (label, args, expected) ->
      Alcotest.(check int)
        ("worker:work " ^ label ^ " exit code")
        expected (run args))
    cases;
  (* JSON mode emits a usage envelope on stderr without starting a worker. *)
  Alcotest.(check int)
    "worker:work json usage error" 2
    (run [ "--json"; "--concurrency"; "0" ])

let test_tinker_project_and_empty_eval () =
  with_cli_temp_dir "camavel_tinker" (fun tmp ->
      let options expr : Camavel_cli.Cmd_tinker.options =
        { root_override = Some tmp; eval_expr = expr; json = true }
      in
      let code_missing, env_missing, _ =
        Camavel_cli.Cmd_tinker.run_tinker
          {
            root_override =
              Some
                (Filename.concat
                   (Filename.get_temp_dir_name ())
                   ("camavel_tinker_missing_" ^ string_of_int (Unix.getpid ())));
            eval_expr = None;
            json = true;
          }
      in
      Alcotest.(check int)
        "tinker missing project exits 2" 2
        (Camavel_cli.Exit_code.to_int code_missing);
      Alcotest.(check bool)
        "tinker missing project ok=false" false env_missing.ok;

      write_cli_file
        (Filename.concat tmp "dune-project")
        "(lang dune 3.25)\n(name acme_blog)\n";
      write_cli_file
        (Filename.concat tmp "app/dune")
        "(library (name acme_blog_app))\n";
      write_cli_file
        (Filename.concat tmp "shared/dune")
        "(library (name acme_blog_shared))\n";
      write_cli_file
        (Filename.concat tmp "bin/dune")
        "(executable (name main))\n";
      mkdir_p_local (Filename.concat tmp "app");
      let code_empty, env_empty, lines =
        Camavel_cli.Cmd_tinker.run_tinker (options (Some "   "))
      in
      Alcotest.(check int)
        "tinker empty eval exits 2" 2
        (Camavel_cli.Exit_code.to_int code_empty);
      Alcotest.(check bool) "tinker empty eval ok=false" false env_empty.ok;
      Alcotest.(check bool)
        "tinker empty eval diagnostic" true
        (match lines with
        | l :: _ -> contains_sub l "must not be empty"
        | [] -> false);
      let init_file = Filename.concat tmp "storage/dev/tinker.init.ml" in
      Alcotest.(check bool)
        "tinker init file written" true
        (Sys.file_exists init_file);
      let init_content =
        In_channel.with_open_bin init_file In_channel.input_all
      in
      Alcotest.(check bool)
        "tinker init references Dev" true
        (contains_sub init_content "module Dev"))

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
  if Camavel_test.Db_harness.sqlite_supports_returning () then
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
        Alcotest.(check int) "sqlite with_tx SELECT 1" 1 one)
  else
    Printf.eprintf
      "SKIP: Dev.with_tx SQLite coverage requires SQLite %s (RETURNING); \
       linked SQLite is %s\n\
       %!"
      Camavel_db.Pool.sqlite_minimum_version
      (Camavel_test.Db_harness.sqlite_version ());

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
      List.iter
        (fun (label, kind, rel) ->
          let code, env, _ =
            Camavel_cli.Cmd_make.run_make ~root_override:tmp ~kind
              ~raw_name:"StoreComment" ~force:true ~json:true ()
          in
          Alcotest.(check int)
            (label ^ " exits 0") 0
            (Camavel_cli.Exit_code.to_int code);
          Alcotest.(check bool) (label ^ " ok") true env.ok;
          Alcotest.(check bool)
            (label ^ " writes " ^ rel)
            true
            (Sys.file_exists (Filename.concat tmp rel)))
        [
          ( "make:request",
            Camavel_cli.Cmd_make.Request,
            "app/http/requests/store_comment.ml" );
          ( "make:job",
            Camavel_cli.Cmd_make.Job { queue = "default" },
            "app/jobs/store_comment.ml" );
          ( "make:policy",
            Camavel_cli.Cmd_make.Policy,
            "app/policies/store_comment_policy.ml" );
          ( "make:mail",
            Camavel_cli.Cmd_make.Mail,
            "app/mail/store_comment_mail.ml" );
        ];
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
          Alcotest.test_case "default probe runner resolves tools" `Quick
            test_doctor_default_probe_runner;
          Alcotest.test_case "doctor CLI JSON envelope" `Quick test_doctor_cli;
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
          Alcotest.test_case
            "all overlay states, diagnostic JSON, and path normalization" `Quick
            test_dev_supervisor_overlay_states;
        ] );
      ( "route_list",
        [
          Alcotest.test_case "route metadata JSON roundtrip and validation"
            `Quick test_route_list_metadata_roundtrip;
        ] );
      ( "healthcheck",
        [
          Alcotest.test_case "probe HTTP outcomes, URL errors, and refusals"
            `Quick test_healthcheck_run_probe;
          Alcotest.test_case "healthcheck CLI usage guards" `Quick
            test_healthcheck_cli_usage;
        ] );
      ( "contract_generate",
        [
          Alcotest.test_case "in-process generation, no-op check, and drift"
            `Quick test_contract_generate_in_process;
        ] );
      ( "skills",
        [
          Alcotest.test_case "snippet parser and ignore guard" `Quick
            test_skills_snippet_parser;
          Alcotest.test_case
            "skills:check findings across skills, docs, and project errors"
            `Quick test_skills_check_findings_project;
          Alcotest.test_case "skills:check TSX and MLX compilation" `Quick
            test_skills_tsx_and_mlx_compilation;
          Alcotest.test_case "new scaffold profiles and conflicts" `Quick
            test_new_scaffold_profiles;
          Alcotest.test_case "new framework vendor setup and errors" `Quick
            test_new_vendor_setup;
        ] );
      ( "tinker_dev",
        [
          Alcotest.test_case "Starter_app.Dev.with_tx SQLite + PG zero leaks"
            `Quick test_dev_with_tx_sqlite_and_postgres;
          Alcotest.test_case "project detection and empty eval guards" `Quick
            test_tinker_project_and_empty_eval;
          Alcotest.test_case "queue:work flag validation and JSON errors" `Quick
            test_worker_cli_flag_validation;
          Alcotest.test_case "make/new name, slug, and path validation" `Quick
            test_make_new_validation_edges;
          Alcotest.test_case "migration runner error exit codes" `Quick
            test_migration_exit_code_mapping;
          Alcotest.test_case "queue:work invalid flag matrix" `Quick
            test_queue_work_flag_validation;
          Alcotest.test_case "queue:failed and retry over SQLite" `Quick
            test_queue_failed_sqlite_inspection;
          Alcotest.test_case "queue retry and failed flag validation" `Quick
            test_queue_retry_flag_validation;
          Alcotest.test_case "migration CLI missing dir and invalid URL errors"
            `Quick test_migration_cli_error_paths;
          Alcotest.test_case "migration CLI success paths" `Quick
            test_migration_cli_success_paths;
          Alcotest.test_case "config:check CLI success and error paths" `Quick
            test_config_check_cli;
          Alcotest.test_case "workflow CLI list, inspect, retry, and cancel"
            `Quick test_workflow_cli_list_inspect_retry_cancel;
          Alcotest.test_case "migration resolve failed nontx over SQLite" `Quick
            test_migration_resolve_failed_nontx_sqlite;
        ] );
    ]
