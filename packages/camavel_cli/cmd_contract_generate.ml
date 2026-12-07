module Contract_ts = Camavel_http.Contract_ts
module Contract_yojson = Camavel_http.Contract_yojson

let default_output_dir ~(target : Contract_ts.target) () =
  match Project_context.detect () with
  | Ok ctx when ctx.layout = Project_context.Monorepo_starter -> (
      match target with
      | Contract_ts.React ->
          if Sys.file_exists "starter-react/resources/js" then
            "starter-react/resources/js/generated"
          else "resources/js/generated"
      | Contract_ts.Vue ->
          if Sys.file_exists "starter/shared" then
            "starter/resources/js/generated"
          else "resources/js/generated")
  | _ ->
      if
        target = Contract_ts.React
        && Sys.file_exists "starter-react/resources/js"
      then "starter-react/resources/js/generated"
      else if Sys.file_exists "starter/shared" then
        "starter/resources/js/generated"
      else "resources/js/generated"

let default_fixtures_dir () =
  if Sys.file_exists "starter/test" then "starter/test/fixtures/contracts"
  else
    match Project_context.detect () with
    | Ok ctx when ctx.layout = Project_context.Monorepo_starter ->
        Filename.concat ctx.dune_root "starter/test/fixtures/contracts"
    | _ -> "test/fixtures/contracts"

let format_manifest_data ?codegen_skipped ?target ~output_dir ~status
    ~custom_fixtures_verified ~drifted_files ~files () =
  let skipped_field =
    match codegen_skipped with
    | Some b -> [ ("codegenSkipped", `Bool b) ]
    | None -> []
  in
  let target_field =
    match target with
    | Some t -> [ ("target", `String (Contract_ts.target_to_string t)) ]
    | None -> []
  in
  let out_field =
    if String.length output_dir > 0 then [ ("outputDir", `String output_dir) ]
    else []
  in
  `Assoc
    ([ ("status", `String status) ]
    @ skipped_field @ target_field @ out_field
    @ [
        ("customFixturesVerified", `Int custom_fixtures_verified);
        ("driftedFiles", `List (List.map (fun f -> `String f) drifted_files));
        ( "files",
          `Assoc
            (List.map
               (fun (name, hash) ->
                 let formatted =
                   if String.starts_with ~prefix:"sha256:" hash then hash
                   else "sha256:" ^ hash
                 in
                 (name, `String formatted))
               files) );
      ])

let fixture_error_to_yojson (e : Contract_yojson.fixture_error) : Yojson.Safe.t
    =
  `Assoc
    [
      ("contract", `String e.contract_name);
      ("fixture", `String e.fixture);
      ("reason", `String e.reason);
    ]

let run_in_process_melange_direct ~fixtures_dir ~contracts =
  let command = "contract:generate" in
  match Contract_yojson.verify_custom_fixtures ~fixtures_dir contracts with
  | Ok verified ->
      let data =
        format_manifest_data ~codegen_skipped:true ~output_dir:""
          ~status:"melange_direct" ~custom_fixtures_verified:verified
          ~drifted_files:[] ~files:[] ()
      in
      let envelope = Cli_json.ok_envelope ~command ~data in
      let human =
        [
          Printf.sprintf
            "contract:generate melange_direct (TypeScript codegen skipped; %d \
             custom fixture(s) verified)"
            verified;
        ]
      in
      (Exit_code.Ok, envelope, human)
  | Error errs ->
      let data =
        `Assoc
          [
            ("status", `String "fixture_error");
            ("codegenSkipped", `Bool true);
            ("customFixturesVerified", `Int 0);
            ("driftedFiles", `List []);
            ("files", `Assoc []);
            ("fixtureErrors", `List (List.map fixture_error_to_yojson errs));
          ]
      in
      let error_items =
        List.map
          (fun (e : Contract_yojson.fixture_error) ->
            {
              Cli_json.code = "custom_fixture_invalid";
              message =
                Printf.sprintf "%s (%s): %s" e.contract_name e.fixture e.reason;
              details = Some (fixture_error_to_yojson e);
            })
          errs
      in
      let human = List.map (fun e -> e.Cli_json.message) error_items in
      let envelope =
        Cli_json.error_envelope ~command ~data ~errors:error_items ()
      in
      (Exit_code.Validation_failed, envelope, human)

let run_in_process_for_target ~target ~output_dir ~fixtures_dir ~check
    ~contracts ~routes =
  let command = "contract:generate" in
  match
    Contract_ts.generate ~target ~output_dir ~fixtures_dir ~check ~contracts
      ~routes ()
  with
  | Ok manifest ->
      let status = if check then "up_to_date" else "generated" in
      let data =
        format_manifest_data ~target ~output_dir ~status
          ~custom_fixtures_verified:manifest.custom_fixtures_verified
          ~drifted_files:[] ~files:manifest.files ()
      in
      let envelope = Cli_json.ok_envelope ~command ~data in
      let human =
        [
          Printf.sprintf
            "contract:generate %s (%s, %d files, %d custom fixture(s) \
             verified) in %s"
            status
            (Contract_ts.target_to_string target)
            (List.length manifest.files)
            manifest.custom_fixtures_verified output_dir;
        ]
      in
      (Exit_code.Ok, envelope, human)
  | Error (Contract_ts.Drift drifted) ->
      let data =
        format_manifest_data ~target ~output_dir ~status:"drift"
          ~custom_fixtures_verified:0 ~drifted_files:drifted ~files:[] ()
      in
      let msg =
        "Generated TypeScript artifacts are out of date: "
        ^ String.concat ", " drifted
      in
      let envelope =
        Cli_json.error_envelope ~command ~data
          ~errors:
            [
              {
                Cli_json.code = "contract_drift";
                message = msg;
                details = Some (`List (List.map (fun f -> `String f) drifted));
              };
            ]
          ()
      in
      (Exit_code.Validation_failed, envelope, [ msg ])
  | Error (Contract_ts.Fixture_errors errs) ->
      let data =
        `Assoc
          [
            ("status", `String "fixture_error");
            ("target", `String (Contract_ts.target_to_string target));
            ("outputDir", `String output_dir);
            ("fixtureErrors", `List (List.map fixture_error_to_yojson errs));
          ]
      in
      let error_items =
        List.map
          (fun (e : Contract_yojson.fixture_error) ->
            {
              Cli_json.code = "custom_fixture_invalid";
              message =
                Printf.sprintf "%s (%s): %s" e.contract_name e.fixture e.reason;
              details = Some (fixture_error_to_yojson e);
            })
          errs
      in
      let human = List.map (fun e -> e.Cli_json.message) error_items in
      let envelope =
        Cli_json.error_envelope ~command ~data ~errors:error_items ()
      in
      (Exit_code.Validation_failed, envelope, human)
  | Error (Contract_ts.Route_errors errs) ->
      let data =
        `Assoc
          [
            ("status", `String "route_error");
            ("target", `String (Contract_ts.target_to_string target));
            ("routeErrors", `List (List.map (fun s -> `String s) errs));
          ]
      in
      let error_items =
        List.map
          (fun msg ->
            { Cli_json.code = "duplicate_route"; message = msg; details = None })
          errs
      in
      let envelope =
        Cli_json.error_envelope ~command ~data ~errors:error_items ()
      in
      (Exit_code.Validation_failed, envelope, errs)
  | Error (Contract_ts.Io_error msg) ->
      let data =
        `Assoc
          [
            ("status", `String "io_error");
            ("target", `String (Contract_ts.target_to_string target));
            ("outputDir", `String output_dir);
          ]
      in
      let envelope =
        Cli_json.error_envelope ~command ~data
          ~errors:
            [ { Cli_json.code = "io_error"; message = msg; details = None } ]
          ()
      in
      (Exit_code.Usage_error, envelope, [ msg ])

let run_in_process ~output_dir ~fixtures_dir ~check ~contracts ~routes =
  run_in_process_for_target ~target:Contract_ts.Vue ~output_dir ~fixtures_dir
    ~check ~contracts ~routes

let run_via_app ~melange_direct ~target ~app_bin ~output_dir ~fixtures_dir
    ~check =
  let command = "contract:generate" in
  match App_introspect.resolve_app_binary ?app_bin () with
  | Error msg ->
      let envelope =
        Cli_json.error_envelope ~command
          ~errors:
            [
              {
                Cli_json.code = "cli_usage_error";
                message = msg;
                details = None;
              };
            ]
          ()
      in
      (Exit_code.Usage_error, envelope, [ msg ])
  | Ok bin -> (
      let args =
        if melange_direct then
          [
            "--camavel-contract-generate";
            "--melange-direct";
            "--fixtures-dir";
            fixtures_dir;
          ]
          @ if check then [ "--check" ] else []
        else
          [
            "--camavel-contract-generate";
            "--target";
            Contract_ts.target_to_string target;
            "--out";
            output_dir;
            "--fixtures-dir";
            fixtures_dir;
          ]
          @ if check then [ "--check" ] else []
      in
      match App_introspect.run_app_json ~app_bin:bin ~args with
      | Error msg ->
          let envelope =
            Cli_json.error_envelope ~command
              ~errors:
                [
                  {
                    Cli_json.code = "cli_usage_error";
                    message = msg;
                    details = None;
                  };
                ]
              ()
          in
          (Exit_code.Usage_error, envelope, [ msg ])
      | Ok (rc, json) ->
          let open Yojson.Safe.Util in
          let status =
            try member "status" json |> to_string with _ -> "error"
          in
          let codegen_skipped =
            try Some (member "codegenSkipped" json |> to_bool) with _ -> None
          in
          let drifted =
            try member "driftedFiles" json |> to_list |> List.map to_string
            with _ -> []
          in
          let verified =
            try member "customFixturesVerified" json |> to_int with _ -> 0
          in
          let files =
            try
              member "files" json |> to_assoc
              |> List.map (fun (k, v) -> (k, to_string v))
            with _ -> []
          in
          let messages =
            try member "messages" json |> to_list |> List.map to_string
            with _ -> []
          in
          let eff_out = if melange_direct then "" else output_dir in
          let eff_target = if melange_direct then None else Some target in
          if rc = 0 then
            let data =
              format_manifest_data ?codegen_skipped ?target:eff_target
                ~output_dir:eff_out ~status ~custom_fixtures_verified:verified
                ~drifted_files:[] ~files ()
            in
            let envelope = Cli_json.ok_envelope ~command ~data in
            let human =
              if messages <> [] then messages
              else if String.equal status "melange_direct" then
                [
                  Printf.sprintf
                    "contract:generate melange_direct (TypeScript codegen \
                     skipped; %d custom fixture(s) verified)"
                    verified;
                ]
              else
                [
                  Printf.sprintf
                    "contract:generate %s (%d files, %d custom fixture(s) \
                     verified) in %s"
                    status (List.length files) verified output_dir;
                ]
            in
            (Exit_code.Ok, envelope, human)
          else
            let exit_code =
              if rc = 1 then Exit_code.Validation_failed
              else Exit_code.Usage_error
            in
            let data =
              format_manifest_data ?codegen_skipped ?target:eff_target
                ~output_dir:eff_out ~status ~custom_fixtures_verified:verified
                ~drifted_files:drifted ~files ()
            in
            let err_code =
              match status with
              | "drift" -> "contract_drift"
              | "fixture_error" -> "custom_fixture_invalid"
              | "route_error" -> "duplicate_route"
              | _ -> "io_error"
            in
            let msgs =
              if messages <> [] then messages
              else [ "contract:generate failed (" ^ status ^ ")" ]
            in
            let errors =
              List.map
                (fun message ->
                  { Cli_json.code = err_code; message; details = None })
                msgs
            in
            let envelope = Cli_json.error_envelope ~command ~data ~errors () in
            (exit_code, envelope, msgs))

let entry ?contracts ?routes () : Subcommand_registry.entry =
  let name = "contract:generate" in
  let synopsis = "Generate or check TypeScript contracts and route helpers." in
  let json_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "json" ]
          ~doc:"Emit deterministic schemaVersion 1 JSON on stdout.")
  in
  let target_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "target" ] ~docv:"TARGET"
          ~doc:
            "Frontend contract target: vue or react (defaults from detected \
             project frontend).")
  in
  let out_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "out"; "o" ] ~docv:"DIR"
          ~doc:"Output directory for generated TypeScript artifacts.")
  in
  let fixtures_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "fixtures-dir" ] ~docv:"DIR"
          ~doc:"Directory containing checked custom contract JSON fixtures.")
  in
  let check_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "check" ]
          ~doc:"Verify generated files match disk without writing.")
  in
  let app_bin_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "app-bin" ] ~docv:"PATH"
          ~doc:
            "Path to built application executable for contract introspection.")
  in
  let action _json target_opt out_opt fixtures_opt check app_bin =
    let detected_ctx = Project_context.detect () in
    let target_res =
      match target_opt with
      | Some raw -> Contract_ts.target_of_string raw
      | None -> (
          match detected_ctx with
          | Ok ctx when ctx.frontend = Project_context.React_ts ->
              Ok Contract_ts.React
          | _ -> Ok Contract_ts.Vue)
    in
    match target_res with
    | Error msg ->
        let envelope =
          Cli_json.error_envelope ~command:name
            ~errors:
              [
                {
                  Cli_json.code = "invalid_target";
                  message = msg;
                  details = None;
                };
              ]
            ()
        in
        (Exit_code.Usage_error, envelope, [ msg ])
    | Ok target -> (
        let is_melange_project =
          match detected_ctx with
          | Ok ctx -> ctx.frontend = Project_context.Melange_react
          | Error _ -> false
        in
        let melange_direct =
          is_melange_project && Option.is_none out_opt
          && Option.is_none target_opt
        in
        let output_dir =
          match out_opt with
          | Some d -> d
          | None -> default_output_dir ~target ()
        in
        let fixtures_dir =
          match fixtures_opt with
          | Some d -> d
          | None -> default_fixtures_dir ()
        in
        match (contracts, routes) with
        | Some cs, Some rs ->
            if melange_direct then
              run_in_process_melange_direct ~fixtures_dir ~contracts:cs
            else
              run_in_process_for_target ~target ~output_dir ~fixtures_dir ~check
                ~contracts:cs ~routes:rs
        | _ ->
            run_via_app ~melange_direct ~target ~app_bin ~output_dir
              ~fixtures_dir ~check)
  in
  let info = Cmdliner.Cmd.info name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ target_arg $ out_arg $ fixtures_arg
        $ check_flag $ app_bin_arg)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }
