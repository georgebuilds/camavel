let argv_requests_json argv =
  let len = Array.length argv in
  let rec loop i =
    if i >= len then false
    else
      let arg = argv.(i) in
      if String.equal arg "--" then false
      else if String.equal arg "--json" then true
      else loop (i + 1)
  in
  loop 1

let extract_concise_error raw =
  let lines =
    String.split_on_char '\n' raw
    |> List.map String.trim
    |> List.filter (fun s -> String.length s > 0)
  in
  let prefix = "camavel: " in
  match List.find_opt (String.starts_with ~prefix) lines with
  | Some line ->
      String.sub line (String.length prefix)
        (String.length line - String.length prefix)
  | None -> ( match lines with [] -> "CLI usage error" | first :: _ -> first)

let version_envelope () =
  let data =
    `Assoc
      [
        ("name", `String "camavel");
        ("version", `String Camavel.Version.current);
        ("ocaml", `String Camavel.Version.ocaml_target);
        ("tagline", `String Camavel.Version.tagline);
      ]
  in
  Cli_json.ok_envelope ~command:"version" ~data

let default_registry () =
  let reg = Subcommand_registry.create_default () in
  Subcommand_registry.register_or_replace reg (Cmd_db_check.entry ());
  Cmd_migrations.register_all reg;
  Subcommand_registry.register_or_replace reg (Cmd_route_list.entry ());
  Subcommand_registry.register_or_replace reg (Cmd_contract_generate.entry ());
  Subcommand_registry.register_or_replace reg Cmd_dev.subcommand;
  Subcommand_registry.register_or_replace reg Cmd_tinker.subcommand;
  Subcommand_registry.register_or_replace reg Cmd_doctor.subcommand;
  Subcommand_registry.register_or_replace reg Cmd_config_check.subcommand;
  Subcommand_registry.register_or_replace reg Cmd_healthcheck.subcommand;
  Subcommand_registry.register_or_replace reg Cmd_new.subcommand;
  Subcommand_registry.register_or_replace reg Cmd_skills.subcommand;
  Cmd_queue.register_all reg;
  Cmd_schedule.register_all reg;
  Cmd_workflow.register_all reg;
  List.iter (Subcommand_registry.register_or_replace reg) Cmd_make.subcommands;
  reg

let run ?registry ~argv () =
  let reg = match registry with Some r -> r | None -> default_registry () in
  let json_requested = argv_requests_json argv in
  ignore (Native_env.detect ());
  let root_info =
    Cmdliner.Cmd.info "camavel" ~version:Camavel.Version.current
      ~doc:Camavel.Version.tagline
  in
  let subcmds =
    Subcommand_registry.list_entries reg
    |> List.map (fun (e : Subcommand_registry.entry) -> e.cmd)
  in
  let root_cmd = Cmdliner.Cmd.group root_info subcmds in
  let help_buf = Buffer.create 512 in
  let err_buf = Buffer.create 512 in
  let help_fmt = Format.formatter_of_buffer help_buf in
  let err_fmt = Format.formatter_of_buffer err_buf in
  let result =
    Cmdliner.Cmd.eval_value ~help:help_fmt ~err:err_fmt ~argv root_cmd
  in
  Format.pp_print_flush help_fmt ();
  Format.pp_print_flush err_fmt ();
  match result with
  | Ok `Version ->
      if json_requested then Cli_json.emit_stdout (version_envelope ())
      else (
        output_string stdout (Buffer.contents help_buf);
        flush stdout);
      Exit_code.to_int Exit_code.Ok
  | Ok `Help ->
      output_string stdout (Buffer.contents help_buf);
      flush stdout;
      Exit_code.to_int Exit_code.Ok
  | Ok (`Ok (code, envelope, human_lines)) ->
      if json_requested then (
        if (not envelope.Cli_json.ok) && human_lines <> [] then
          Cli_json.emit_stderr_lines human_lines;
        Cli_json.emit_stdout envelope)
      else if envelope.Cli_json.ok then (
        List.iter print_endline human_lines;
        flush stdout)
      else Cli_json.emit_stderr_lines human_lines;
      Exit_code.to_int code
  | Error (`Parse | `Term | `Exn) ->
      let err_text = Buffer.contents err_buf in
      if String.length err_text > 0 then (
        output_string stderr err_text;
        flush stderr);
      if json_requested then
        let message = extract_concise_error err_text in
        let envelope =
          Cli_json.error_envelope ~command:"cli"
            ~errors:
              [
                {
                  Cli_json.code =
                    Exit_code.default_error_code Exit_code.Usage_error;
                  message;
                  details = None;
                };
              ]
            ()
        in
        Cli_json.emit_stdout envelope
      else ();
      Exit_code.to_int Exit_code.Usage_error
