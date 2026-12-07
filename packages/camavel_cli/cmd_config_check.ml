(* MIT License. Cmdliner subcommand [camavel config:check]. *)

let command_name = "config:check"

let file_exists p =
  try Sys.file_exists p && not (Sys.is_directory p) with Sys_error _ -> false

let file_size p =
  try Some (Int64.of_int (Unix.stat p).Unix.st_size)
  with Unix.Unix_error _ -> None

let load_dotenv_opt ~dotenv_path =
  match dotenv_path with
  | Some raw -> (
      let p = String.trim raw in
      if not (Sys.file_exists p) then
        Error
          ("dotenv_not_found", Printf.sprintf "Dotenv file does not exist: %s" p)
      else
        try
          let content = In_channel.with_open_bin p In_channel.input_all in
          match Camavel.Dotenv.parse_string content with
          | Ok pairs -> Ok pairs
          | Error errs ->
              let msg =
                String.concat "; "
                  (List.map
                     (Format.asprintf "%a" Camavel.Dotenv.pp_parse_error)
                     errs)
              in
              Error ("dotenv_parse_error", msg)
        with Sys_error msg -> Error ("dotenv_read_error", msg))
  | None -> (
      let default_p =
        match Sys.getenv_opt "CAMAVEL_DOTENV_PATH" with
        | Some p when String.length (String.trim p) > 0 -> Some (String.trim p)
        | _ ->
            if Sys.file_exists ".env" then Some ".env"
            else if Sys.file_exists "starter/.env" then Some "starter/.env"
            else None
      in
      match default_p with
      | None -> Ok []
      | Some p when not (Sys.file_exists p) -> Ok []
      | Some p -> (
          try
            let content = In_channel.with_open_bin p In_channel.input_all in
            match Camavel.Dotenv.parse_string content with
            | Ok pairs -> Ok pairs
            | Error errs ->
                let msg =
                  String.concat "; "
                    (List.map
                       (Format.asprintf "%a" Camavel.Dotenv.pp_parse_error)
                       errs)
                in
                Error ("dotenv_parse_error", msg)
          with Sys_error msg -> Error ("dotenv_read_error", msg)))

let format_human_report (r : Camavel.Config_check.report) =
  let header =
    Printf.sprintf "config:check (env=%s, ok=%b):"
      (Camavel.Config.App_env.to_string r.target_env)
      r.ok
  in
  let check_lines =
    List.map
      (fun (c : Camavel.Config_check.check_item) ->
        let tag =
          match c.status with
          | Camavel.Config_check.Pass -> "PASS"
          | Camavel.Config_check.Warn -> "WARN"
          | Camavel.Config_check.Fail -> "FAIL"
        in
        let base =
          Printf.sprintf "  [%s] %s (%s): %s" tag c.id c.code c.message
        in
        match c.remediation with
        | Some rem when c.status = Camavel.Config_check.Fail ->
            base ^ " -> " ^ rem
        | _ -> base)
      r.checks
  in
  let boot_lines =
    List.map
      (fun (i : Camavel.Config.Boot_error.issue) ->
        Printf.sprintf "  [BOOT] %s (%s): %s" i.key i.code i.message)
      r.boot_issues
  in
  header :: (check_lines @ boot_lines)

let evaluate_from_env ?env_override ?dotenv_path ?public_dir
    ?(allow_chaos_probes = false) ?(tls_min_days = 14)
    ?(process_env = Sys.getenv_opt) () =
  if tls_min_days < 0 then
    let msg = "--tls-min-days must be a non-negative integer." in
    let err =
      { Cli_json.code = "invalid_tls_min_days"; message = msg; details = None }
    in
    let envelope =
      Cli_json.error_envelope ~command:command_name ~errors:[ err ] ()
    in
    (Exit_code.Usage_error, envelope, [ msg ])
  else
    let env_res =
      match env_override with
      | None -> Ok None
      | Some raw -> (
          match Camavel.Config.App_env.of_string raw with
          | Ok e -> Ok (Some e)
          | Error msg -> Error msg)
    in
    match env_res with
    | Error msg ->
        let err =
          { Cli_json.code = "invalid_env"; message = msg; details = None }
        in
        let envelope =
          Cli_json.error_envelope ~command:command_name ~errors:[ err ] ()
        in
        (Exit_code.Usage_error, envelope, [ msg ])
    | Ok target_env -> (
        match load_dotenv_opt ~dotenv_path with
        | Error (err_code, msg) ->
            let err =
              { Cli_json.code = err_code; message = msg; details = None }
            in
            let envelope =
              Cli_json.error_envelope ~command:command_name ~errors:[ err ] ()
            in
            (Exit_code.Config_error, envelope, [ msg ])
        | Ok dotenv_pairs ->
            let source =
              Camavel.Config.Source.make ~dotenv:dotenv_pairs ~env:process_env
                ()
            in
            let report =
              Camavel.Config_check.evaluate ?target_env
                ?public_dir_override:public_dir ~allow_chaos_probes
                ~tls_min_days ~source ~file_exists ~file_size ()
            in
            let data = Camavel.Config_check.report_to_yojson report in
            let human = format_human_report report in
            if report.ok then
              let envelope = Cli_json.ok_envelope ~command:command_name ~data in
              (Exit_code.Ok, envelope, human)
            else
              let check_errors =
                List.filter_map
                  (fun (c : Camavel.Config_check.check_item) ->
                    if c.status = Camavel.Config_check.Fail then
                      Some
                        {
                          Cli_json.code = c.code;
                          message = c.message;
                          details =
                            Some
                              (`Assoc
                                 [
                                   ("checkId", `String c.id);
                                   ("key", `String c.key);
                                   ( "remediation",
                                     match c.remediation with
                                     | None -> `Null
                                     | Some r -> `String r );
                                 ]);
                        }
                    else None)
                  report.checks
              in
              let boot_errors =
                List.map
                  (fun (i : Camavel.Config.Boot_error.issue) ->
                    {
                      Cli_json.code = i.code;
                      message = i.message;
                      details = Some (`Assoc [ ("key", `String i.key) ]);
                    })
                  report.boot_issues
              in
              let errors =
                match check_errors @ boot_errors with
                | [] ->
                    [
                      {
                        Cli_json.code = "config_error";
                        message = "Configuration check failed.";
                        details = None;
                      };
                    ]
                | xs -> xs
              in
              let envelope =
                Cli_json.error_envelope ~command:command_name ~data ~errors ()
              in
              (Exit_code.Config_error, envelope, human))

let subcommand : Subcommand_registry.entry =
  let synopsis =
    "Verify production configuration, key entropy, Vite manifest, and proxy \
     CIDR invariants."
  in
  let json_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "json" ]
          ~doc:"Emit deterministic schemaVersion 1 JSON output on stdout.")
  in
  let env_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "env" ] ~docv:"ENV"
          ~doc:
            "Target environment to evaluate (development, test, or production).")
  in
  let dotenv_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "dotenv" ] ~docv:"PATH"
          ~doc:"Optional explicit .env file path to load before overlaying env.")
  in
  let public_dir_arg =
    Cmdliner.Arg.(
      value
      & opt (some string) None
      & info [ "public-dir" ] ~docv:"DIR"
          ~doc:
            "Override PUBLIC_DIR when verifying the Vite manifest and assets.")
  in
  let allow_chaos_flag =
    Cmdliner.Arg.(
      value & flag
      & info [ "allow-chaos-probes" ]
          ~doc:
            "Explicitly allow CAMAVEL_ENABLE_CHAOS_PROBES=true during isolated \
             drills.")
  in
  let tls_min_days_arg =
    Cmdliner.Arg.(
      value & opt int 14
      & info [ "tls-min-days" ] ~docv:"DAYS"
          ~doc:
            "Minimum remaining certificate validity window in days when \
             TLS_CERT_PATH and TLS_KEY_PATH are configured (default 14).")
  in
  let action _json env_override dotenv_path public_dir allow_chaos_probes
      tls_min_days =
    evaluate_from_env ?env_override ?dotenv_path ?public_dir ~allow_chaos_probes
      ~tls_min_days ()
  in
  let info = Cmdliner.Cmd.info command_name ~doc:synopsis in
  let cmd =
    Cmdliner.Cmd.v info
      Cmdliner.Term.(
        const action $ json_flag $ env_arg $ dotenv_arg $ public_dir_arg
        $ allow_chaos_flag $ tls_min_days_arg)
  in
  { Subcommand_registry.name = command_name; synopsis; implemented = true; cmd }
