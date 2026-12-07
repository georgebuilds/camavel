let capture_run ~registry argv =
  flush stdout;
  flush stderr;
  let orig_stdout = Unix.dup Unix.stdout in
  let orig_stderr = Unix.dup Unix.stderr in
  let out_r, out_w = Unix.pipe () in
  let err_r, err_w = Unix.pipe () in
  let read_all fd =
    let ic = Unix.in_channel_of_descr fd in
    let buf = Buffer.create 256 in
    (try
       while true do
         Buffer.add_string buf (input_line ic);
         Buffer.add_char buf '\n'
       done
     with End_of_file -> ());
    close_in ic;
    Buffer.contents buf
  in
  let code =
    Fun.protect
      ~finally:(fun () ->
        flush stdout;
        flush stderr;
        Unix.dup2 orig_stdout Unix.stdout;
        Unix.dup2 orig_stderr Unix.stderr;
        Unix.close orig_stdout;
        Unix.close orig_stderr;
        Unix.close out_w;
        Unix.close err_w)
      (fun () ->
        Unix.dup2 out_w Unix.stdout;
        Unix.dup2 err_w Unix.stderr;
        Camavel_cli.Cli_runner.run ?registry ~argv ())
  in
  let stdout_str = read_all out_r in
  let stderr_str = read_all err_r in
  (code, stdout_str, stderr_str)

let test_shared_primitives () =
  Alcotest.(check bool)
    "patch keep" true
    (Camavel_shared.Patch.apply ~current:(Some "a") Keep = Some "a");
  Alcotest.(check bool)
    "patch clear" true
    (Camavel_shared.Patch.apply ~current:(Some "a") Clear = None);
  Alcotest.(check bool)
    "patch required clear rejected" true
    (Camavel_shared.Patch.apply_required ~current:"a" Clear
    = Error `Cannot_clear_required);
  let module Prefixed = Camavel_shared.Ids.Make_string_id (struct
    let brand = "OrgId"
    let prefix = Some "org_"
    let max_length = 32
  end) in
  Alcotest.(check bool)
    "prefixed id ok" true
    (Result.is_ok (Prefixed.of_string "org_123"));
  Alcotest.(check bool)
    "prefixed id bad" true
    (Result.is_error (Prefixed.of_string "usr_123"));
  Alcotest.(check bool)
    "team slug valid" true
    (Result.is_ok (Camavel_shared.Ids.Team_slug.of_string "team-alpha-1"));
  Alcotest.(check bool)
    "team slug rejects leading hyphen" true
    (Result.is_error (Camavel_shared.Ids.Team_slug.of_string "-bad"));
  let errs =
    Camavel_shared.Field_errors.merge
      (Camavel_shared.Field_errors.singleton ~field:"email" "required")
      (Camavel_shared.Field_errors.singleton ~field:"email" "invalid")
  in
  Alcotest.(check (list string))
    "field errors merged" [ "required"; "invalid" ]
    (Camavel_shared.Field_errors.for_field errs ~field:"email");
  let named_c =
    Camavel_shared.Contract.named "Email" Camavel_shared.Contract.string
  in
  Alcotest.(check (option string))
    "contract schema name" (Some "Email")
    (Camavel_shared.Contract.schema_name named_c)

let test_shims_and_argon2 () =
  Camavel_db.ensure_bytecode_shim ();
  Camavel.ensure_runtime_shims ();
  let encoded_len =
    Argon2.encoded_len ~t_cost:1 ~m_cost:1024 ~parallelism:1 ~salt_len:16
      ~hash_len:32 ~kind:Argon2.ID
  in
  match
    Argon2.ID.hash_encoded ~t_cost:1 ~m_cost:1024 ~parallelism:1
      ~pwd:"camavel-pass" ~salt:"abcdef0123456789" ~hash_len:32 ~encoded_len
  with
  | Ok encoded -> (
      let raw = Argon2.ID.encoded_to_string encoded in
      Alcotest.(check bool)
        "argon2id prefix" true
        (String.starts_with ~prefix:"$argon2id$" raw);
      match Argon2.ID.verify ~encoded ~pwd:"camavel-pass" with
      | Ok true -> ()
      | Ok false -> Alcotest.fail "Argon2id verify failed"
      | Error err -> Alcotest.fail (Argon2.ErrorCodes.message err))
  | Error err -> Alcotest.fail (Argon2.ErrorCodes.message err)

let test_application_hooks_order () =
  let r1 : Camavel_shared.Route.Meta.t =
    {
      name = "home";
      group = Web;
      meth = GET;
      access = "public";
      pattern = "/";
      params = [];
    }
  in
  let r2 : Camavel_shared.Route.Meta.t =
    {
      name = "posts.store";
      group = Api;
      meth = POST;
      access = "authenticated";
      pattern = "/api/posts";
      params = [];
    }
  in
  let dummy_cmd name : Camavel.Application.cli_subcommand =
    {
      name;
      synopsis = "Synopsis for " ^ name;
      owner_hint = None;
      run =
        (fun _ ->
          {
            Camavel.Application.exit_code = 0;
            data = `Null;
            human_lines = [];
            errors = [];
          });
    }
  in
  let app =
    Camavel.Application.empty ~app_name:"demo"
    |> Camavel.Application.with_routes [ r1 ]
    |> Camavel.Application.with_routes [ r2 ]
    |> Camavel.Application.with_cli_commands [ dummy_cmd "first" ]
    |> Camavel.Application.with_cli_commands [ dummy_cmd "second" ]
    |> Camavel.Application.with_migrations
         (Camavel_migrations.Migration_source.make ~namespace:"core"
            ~directory:"db/core" ())
    |> Camavel.Application.with_migrations
         (Camavel_migrations.Migration_source.make ~namespace:"app"
            ~directory:"db/app" ())
  in
  Alcotest.(check string) "app name" "demo" (Camavel.Application.app_name app);
  Alcotest.(check (list string))
    "route order" [ "home"; "posts.store" ]
    (Camavel.Application.routes app
    |> List.map (fun (r : Camavel_shared.Route.Meta.t) -> r.name));
  Alcotest.(check (list string))
    "cli order" [ "first"; "second" ]
    (Camavel.Application.cli_commands app
    |> List.map (fun (c : Camavel.Application.cli_subcommand) -> c.name));
  Alcotest.(check (list string))
    "migration order" [ "core"; "app" ]
    (Camavel.Application.migration_sources app
    |> List.map (fun (m : Camavel_migrations.Migration_source.t) -> m.namespace)
    )

let test_application_lifo_normal_and_exception () =
  Camavel_test.Harness.run_eio @@ fun _env ->
  let events = ref [] in
  let record tag = events := !events @ [ tag ] in
  let app =
    Camavel.Application.empty ~app_name:"lifo"
    |> Camavel.Application.with_resource ~label:"first"
         ~acquire:(fun ~sw:_ ->
           record "acq:first";
           "first")
         ~release:(fun s -> record ("rel:" ^ s))
    |> Camavel.Application.with_resource ~label:"second"
         ~acquire:(fun ~sw:_ ->
           record "acq:second";
           "second")
         ~release:(fun s -> record ("rel:" ^ s))
    |> Camavel.Application.with_resource ~label:"third"
         ~acquire:(fun ~sw:_ ->
           record "acq:third";
           "third")
         ~release:(fun s -> record ("rel:" ^ s))
  in
  Eio.Switch.run (fun sw ->
      let res =
        Camavel.Application.with_managed_resources ~sw app (fun () ->
            record "body";
            42)
      in
      Alcotest.(check int) "body return" 42 res);
  Alcotest.(check (list string))
    "normal lifo order"
    [
      "acq:first";
      "acq:second";
      "acq:third";
      "body";
      "rel:third";
      "rel:second";
      "rel:first";
    ]
    !events;
  events := [];
  let raised = ref false in
  (try
     Eio.Switch.run (fun sw ->
         Camavel.Application.with_managed_resources ~sw app (fun () ->
             record "body-fail";
             failwith "boom"))
   with Failure _ -> raised := true);
  Alcotest.(check bool) "exception propagated" true !raised;
  Alcotest.(check (list string))
    "exception lifo order"
    [
      "acq:first";
      "acq:second";
      "acq:third";
      "body-fail";
      "rel:third";
      "rel:second";
      "rel:first";
    ]
    !events

let test_application_lifo_cancellation () =
  Camavel_test.Harness.run_eio @@ fun _env ->
  let events = ref [] in
  let record tag = events := !events @ [ tag ] in
  let app =
    Camavel.Application.empty ~app_name:"lifo-cancel"
    |> Camavel.Application.with_resource ~label:"db"
         ~acquire:(fun ~sw:_ ->
           record "acq:db";
           "db")
         ~release:(fun s -> record ("rel:" ^ s))
    |> Camavel.Application.with_resource ~label:"cache"
         ~acquire:(fun ~sw:_ ->
           record "acq:cache";
           "cache")
         ~release:(fun s -> record ("rel:" ^ s))
  in
  let acquired_p, acquired_r = Eio.Promise.create () in
  let cancelled_seen = ref false in
  Eio.Fiber.first
    (fun () ->
      try
        Eio.Switch.run (fun sw ->
            Camavel.Application.with_managed_resources ~sw app (fun () ->
                Eio.Promise.resolve acquired_r ();
                let never_p, _ = Eio.Promise.create () in
                Eio.Promise.await never_p))
      with Eio.Cancel.Cancelled _ as exn ->
        cancelled_seen := true;
        raise exn)
    (fun () -> Eio.Promise.await acquired_p);
  Alcotest.(check bool) "cancellation observed" true !cancelled_seen;
  Alcotest.(check (list string))
    "cancelled lifo order"
    [ "acq:db"; "acq:cache"; "rel:cache"; "rel:db" ]
    !events

let test_exit_codes_and_json_separation () =
  let all_codes =
    [
      (Camavel_cli.Exit_code.Ok, 0, "");
      (Camavel_cli.Exit_code.Validation_failed, 1, "validation_failed");
      (Camavel_cli.Exit_code.Usage_error, 2, "cli_usage_error");
      (Camavel_cli.Exit_code.Config_error, 3, "config_error");
      (Camavel_cli.Exit_code.Runtime_io_error, 4, "runtime_io_error");
      (Camavel_cli.Exit_code.Drift_or_query_mismatch, 5, "drift_detected");
    ]
  in
  let reg = Camavel_cli.Subcommand_registry.create_default () in
  List.iter
    (fun (code, expected_int, expected_err_code) ->
      Alcotest.(check int)
        "to_int" expected_int
        (Camavel_cli.Exit_code.to_int code);
      Alcotest.(check int)
        "of_int roundtrip" expected_int
        (Camavel_cli.Exit_code.of_int expected_int
        |> Camavel_cli.Exit_code.to_int);
      Alcotest.(check string)
        "default_error_code" expected_err_code
        (Camavel_cli.Exit_code.default_error_code code);
      let cmd_name = Printf.sprintf "probe-%d" expected_int in
      let json_flag =
        Cmdliner.Arg.(value & flag & info [ "json" ] ~doc:"JSON mode.")
      in
      let cmd =
        Cmdliner.Cmd.v
          (Cmdliner.Cmd.info cmd_name ~doc:"Probe command")
          Cmdliner.Term.(
            const (fun _json ->
                if expected_int = 0 then
                  ( code,
                    Camavel_cli.Cli_json.ok_envelope ~command:cmd_name
                      ~data:(`Assoc [ ("code", `Int 0) ]),
                    [ "probe ok" ] )
                else
                  let env =
                    Camavel_cli.Cli_json.error_envelope ~command:cmd_name
                      ~errors:
                        [
                          {
                            Camavel_cli.Cli_json.code = expected_err_code;
                            message = "probe failure";
                            details = Some (`Int expected_int);
                          };
                        ]
                      ()
                  in
                  (code, env, [ "human diagnostic for " ^ cmd_name ]))
            $ json_flag)
      in
      Camavel_cli.Subcommand_registry.register_or_replace reg
        {
          Camavel_cli.Subcommand_registry.name = cmd_name;
          synopsis = "Probe command";
          implemented = true;
          cmd;
        };
      let rc, out_s, err_s =
        capture_run ~registry:(Some reg) [| "camavel"; cmd_name; "--json" |]
      in
      Alcotest.(check int) ("exit code " ^ cmd_name) expected_int rc;
      let parsed = Yojson.Safe.from_string (String.trim out_s) in
      let open Yojson.Safe.Util in
      Alcotest.(check int)
        "schemaVersion" 1
        (member "schemaVersion" parsed |> to_int);
      Alcotest.(check bool)
        "ok field" (expected_int = 0)
        (member "ok" parsed |> to_bool);
      if expected_int = 0 then
        Alcotest.(check string) "stderr empty on ok" "" err_s
      else
        Alcotest.(check bool)
          "human diagnostic on stderr" true
          (String.length (String.trim err_s) > 0))
    all_codes;
  (* Unknown flag with --json must exit 2, emit valid JSON on stdout, and diagnostics on stderr *)
  let rc, out_s, err_s =
    capture_run ~registry:None [| "camavel"; "--unknown-flag"; "--json" |]
  in
  Alcotest.(check int) "unknown flag exit 2" 2 rc;
  let parsed = Yojson.Safe.from_string (String.trim out_s) in
  let open Yojson.Safe.Util in
  Alcotest.(check int)
    "parse error schemaVersion" 1
    (member "schemaVersion" parsed |> to_int);
  Alcotest.(check bool)
    "parse error ok false" false
    (member "ok" parsed |> to_bool);
  Alcotest.(check string)
    "parse error command" "cli"
    (member "command" parsed |> to_string);
  Alcotest.(check bool)
    "parse error stderr non-empty" true
    (String.length (String.trim err_s) > 0);
  (* Skeleton slot in create_default () returns exit 2 with not_implemented *)
  let skeleton_reg = Camavel_cli.Subcommand_registry.create_default () in
  let rc_m, out_m, err_m =
    capture_run ~registry:(Some skeleton_reg)
      [| "camavel"; "migrate"; "--json" |]
  in
  Alcotest.(check int) "skeleton migrate exit 2" 2 rc_m;
  let parsed_m = Yojson.Safe.from_string (String.trim out_m) in
  Alcotest.(check string)
    "skeleton command" "migrate"
    (member "command" parsed_m |> to_string);
  Alcotest.(check bool)
    "skeleton stderr non-empty" true
    (String.length (String.trim err_m) > 0)

let test_subcommand_registry () =
  let reg = Camavel_cli.Subcommand_registry.create_default () in
  let expected_23 =
    [
      "version";
      "new";
      "dev";
      "tinker";
      "migrate";
      "migrate:status";
      "migrate:pretend";
      "migrate:check-drift";
      "db:check";
      "route:list";
      "contract:generate";
      "doctor";
      "config:check";
      "healthcheck";
      "skills:check";
      "queue:work";
      "queue:failed";
      "queue:retry";
      "schedule:list";
      "schedule:run";
      "schedule:work";
      "workflow:list";
      "workflow:inspect";
      "workflow:retry";
      "workflow:cancel";
      "make:migration";
      "make:controller";
      "make:request";
      "make:model";
      "make:job";
      "make:policy";
      "make:mail";
    ]
  in
  Alcotest.(check (list string))
    "canonical 26 grammar" expected_23
    Camavel_cli.Subcommand_registry.canonical_grammar;
  List.iter
    (fun name ->
      match Camavel_cli.Subcommand_registry.find reg name with
      | None -> Alcotest.fail ("Missing canonical subcommand: " ^ name)
      | Some entry ->
          let expected_impl = String.equal name "version" in
          Alcotest.(check bool)
            ("implemented flag for " ^ name)
            expected_impl entry.implemented)
    expected_23;
  let dummy_cmd name =
    let json_flag =
      Cmdliner.Arg.(value & flag & info [ "json" ] ~doc:"JSON mode.")
    in
    Cmdliner.Cmd.v
      (Cmdliner.Cmd.info name ~doc:"Replaced handler")
      Cmdliner.Term.(
        const (fun _ ->
            ( Camavel_cli.Exit_code.Ok,
              Camavel_cli.Cli_json.ok_envelope ~command:name ~data:`Null,
              [ "custom ok" ] ))
        $ json_flag)
  in
  let dup_entry : Camavel_cli.Subcommand_registry.entry =
    {
      name = "migrate";
      synopsis = "Replaced migrate";
      implemented = true;
      cmd = dummy_cmd "migrate";
    }
  in
  Alcotest.(check bool)
    "duplicate register rejected" true
    (Camavel_cli.Subcommand_registry.register reg dup_entry
    = Error (`Duplicate_subcommand "migrate"));
  Camavel_cli.Subcommand_registry.register_or_replace reg dup_entry;
  (match Camavel_cli.Subcommand_registry.find reg "migrate" with
  | Some entry ->
      Alcotest.(check bool) "replaced implemented" true entry.implemented
  | None -> Alcotest.fail "migrate vanished after replace");
  let rc, out_s, _ =
    capture_run ~registry:(Some reg) [| "camavel"; "migrate"; "--json" |]
  in
  Alcotest.(check int) "replaced migrate exits 0" 0 rc;
  let parsed = Yojson.Safe.from_string (String.trim out_s) in
  Alcotest.(check bool)
    "replaced migrate ok" true
    Yojson.Safe.Util.(member "ok" parsed |> to_bool)

let test_native_env () =
  let linux_res =
    Camavel_cli.Native_env.detect ~is_macos:false ~probe_roots:[ "/fake/hb" ]
      ~dir_exists:(fun _ -> true)
      ()
  in
  Alcotest.(check (list string)) "linux lib dirs" [] linux_res.library_dirs;
  Alcotest.(check (list string)) "linux bin dirs" [] linux_res.bin_dirs;
  let existing =
    [
      "/fake/hb/opt/libpq/lib";
      "/fake/hb/opt/sqlite/lib";
      "/fake/hb/opt/argon2/lib";
      "/fake/hb/opt/libffi/lib";
      "/fake/hb/lib";
      "/fake/hb/opt/libpq/lib/pkgconfig";
      "/fake/hb/opt/libpq/include";
      "/fake/hb/opt/libpq/bin";
    ]
  in
  let dir_exists p = List.mem p existing in
  let darwin_res =
    Camavel_cli.Native_env.detect ~is_macos:true
      ~probe_roots:[ "/fake/hb"; "/fake/hb" ] ~dir_exists ()
  in
  Alcotest.(check (list string))
    "darwin library_dirs deduped"
    [
      "/fake/hb/opt/libpq/lib";
      "/fake/hb/opt/sqlite/lib";
      "/fake/hb/opt/argon2/lib";
      "/fake/hb/opt/libffi/lib";
      "/fake/hb/lib";
    ]
    darwin_res.library_dirs;
  Alcotest.(check (list string))
    "darwin pkgconfig_dirs"
    [ "/fake/hb/opt/libpq/lib/pkgconfig" ]
    darwin_res.pkgconfig_dirs;
  Alcotest.(check (list string))
    "darwin include_dirs"
    [ "/fake/hb/opt/libpq/include" ]
    darwin_res.include_dirs;
  Alcotest.(check (list string))
    "darwin bin_dirs"
    [ "/fake/hb/opt/libpq/bin" ]
    darwin_res.bin_dirs;
  let base_env =
    [
      ("USER_VAR", "keep-me");
      ("LIBRARY_PATH", "/custom/lib:/fake/hb/opt/libpq/lib");
      ("PATH", "/usr/bin:/bin");
    ]
  in
  let merged = Camavel_cli.Native_env.apply_to_env darwin_res base_env in
  Alcotest.(check (option string))
    "unrelated var preserved" (Some "keep-me")
    (List.assoc_opt "USER_VAR" merged);
  Alcotest.(check (option string))
    "LIBRARY_PATH prepended and deduped"
    (Some
       "/fake/hb/opt/libpq/lib:/fake/hb/opt/sqlite/lib:/fake/hb/opt/argon2/lib:/fake/hb/opt/libffi/lib:/fake/hb/lib:/custom/lib")
    (List.assoc_opt "LIBRARY_PATH" merged);
  Alcotest.(check (option string))
    "PATH prepended preserving user dirs"
    (Some "/fake/hb/opt/libpq/bin:/usr/bin:/bin")
    (List.assoc_opt "PATH" merged);
  Alcotest.(check (option string))
    "PKG_CONFIG_PATH created" (Some "/fake/hb/opt/libpq/lib/pkgconfig")
    (List.assoc_opt "PKG_CONFIG_PATH" merged);
  Alcotest.(check (option string))
    "C_INCLUDE_PATH created" (Some "/fake/hb/opt/libpq/include")
    (List.assoc_opt "C_INCLUDE_PATH" merged)

let () =
  Alcotest.run "camavel_workspace_foundation"
    [
      ( "shared",
        [ Alcotest.test_case "shared primitives" `Quick test_shared_primitives ]
      );
      ( "shims",
        [
          Alcotest.test_case "bytecode shim and argon2 preload" `Quick
            test_shims_and_argon2;
        ] );
      ( "application",
        [
          Alcotest.test_case "hook registration order" `Quick
            test_application_hooks_order;
          Alcotest.test_case "lifo release normal and exception" `Quick
            test_application_lifo_normal_and_exception;
          Alcotest.test_case "lifo release on cancellation" `Quick
            test_application_lifo_cancellation;
        ] );
      ( "cli",
        [
          Alcotest.test_case "exit codes 0..5 and json separation" `Quick
            test_exit_codes_and_json_separation;
          Alcotest.test_case "subcommand registry grammar and override" `Quick
            test_subcommand_registry;
          Alcotest.test_case "native_env detection and merge" `Quick
            test_native_env;
        ] );
    ]
