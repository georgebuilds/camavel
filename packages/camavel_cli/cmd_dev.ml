open Cmdliner

let subcommand : Subcommand_registry.entry =
  let name = "dev" in
  let synopsis = "Start the live-reloading Camavel development supervisor." in
  let json_flag =
    Arg.(
      value & flag
      & info [ "json" ]
          ~doc:"Emit deterministic schemaVersion 1 JSON on stdout.")
  in
  let host_arg =
    Arg.(
      value & opt string "127.0.0.1"
      & info [ "host" ] ~docv:"HOST"
          ~doc:"TCP listen address for the development server.")
  in
  let port_arg =
    Arg.(
      value & opt int 8000
      & info [ "port"; "p" ] ~docv:"PORT"
          ~doc:"TCP listen port for the development server.")
  in
  let mode_arg =
    let mode_enum =
      Arg.enum
        [
          ("proxy-unix-fd", Dev_supervisor.Proxy_unix_fd);
          ("direct-fd", Dev_supervisor.Direct_fd);
        ]
    in
    Arg.(
      value
      & opt mode_enum Dev_supervisor.Proxy_unix_fd
      & info [ "mode" ] ~docv:"MODE"
          ~doc:
            "Supervisor socket handoff mode: proxy-unix-fd (default) or \
             direct-fd.")
  in
  let worker_target_arg =
    Arg.(
      value
      & opt (some string) None
      & info [ "worker-target" ] ~docv:"TARGET"
          ~doc:
            "Dune build target for the supervised HTTP worker (defaults from \
             project layout).")
  in
  let socket_dir_arg =
    Arg.(
      value
      & opt (some string) None
      & info [ "socket-dir" ] ~docv:"DIR"
          ~doc:
            "Directory for per-generation Unix domain sockets (defaults to \
             <app_root>/storage/dev).")
  in
  let drain_timeout_arg =
    Arg.(
      value & opt float 5.0
      & info [ "drain-timeout" ] ~docv:"SECONDS"
          ~doc:"Graceful SIGTERM drain timeout in seconds before SIGKILL.")
  in
  let ready_timeout_arg =
    Arg.(
      value & opt float 10.0
      & info [ "ready-timeout" ] ~docv:"SECONDS"
          ~doc:"Worker readiness handshake timeout in seconds.")
  in
  let park_timeout_arg =
    Arg.(
      value & opt float 10.0
      & info [ "swap-park-timeout" ] ~docv:"SECONDS"
          ~doc:"Maximum request park duration during cold or recovery swaps.")
  in
  let no_vite_arg =
    Arg.(
      value & flag
      & info [ "no-vite" ]
          ~doc:"Disable automatic companion Vite dev server process.")
  in
  let vite_port_arg =
    Arg.(
      value
      & opt (some int) None
      & info [ "vite-port" ] ~docv:"PORT"
          ~doc:
            "Port for the companion Vite dev server (defaults to 18350 for Vue \
             3, 18351 for Melange, or 18352 for TypeScript React).")
  in
  let json_events_arg =
    Arg.(
      value & flag
      & info [ "json-events" ]
          ~doc:"Emit newline-delimited JSON lifecycle events on stderr.")
  in
  let root_arg =
    Arg.(
      value
      & opt (some string) None
      & info [ "root" ] ~docv:"DIR"
          ~doc:"Project root directory override (defaults to cwd walk-up).")
  in
  let action _json host port mode worker_target_opt socket_dir_opt
      drain_timeout_s ready_timeout_s swap_park_timeout_s no_vite vite_port
      json_events root_override =
    match Project_context.detect ?start_dir:root_override () with
    | Error msg ->
        let envelope =
          Cli_json.error_envelope ~command:name
            ~errors:
              [
                {
                  Cli_json.code = "project_not_found";
                  message = msg;
                  details = None;
                };
              ]
            ()
        in
        (Exit_code.Usage_error, envelope, [ msg ])
    | Ok ctx ->
        let worker_target =
          Option.value ~default:ctx.worker_target worker_target_opt
        in
        let extra_watch_targets = Option.to_list ctx.melange_watch_target in
        let vite_port =
          match vite_port with
          | Some p -> p
          | None -> (
              match ctx.frontend with
              | Project_context.Melange_react -> 18351
              | Project_context.React_ts -> 18352
              | Project_context.Vue_ts -> 18350)
        in
        let socket_dir =
          match socket_dir_opt with
          | Some d -> d
          | None -> Filename.concat ctx.app_root "storage/dev"
        in
        let config : Dev_supervisor.config =
          {
            dune_root = ctx.dune_root;
            app_root = ctx.app_root;
            frontend = ctx.frontend;
            host;
            port;
            mode;
            worker_target;
            extra_watch_targets;
            socket_dir;
            drain_timeout_s;
            ready_timeout_s;
            swap_park_timeout_s;
            vite_enabled = not no_vite;
            vite_port;
            json_events;
          }
        in
        Eio_main.run (fun env ->
            Eio.Switch.run (fun sw -> Dev_supervisor.run ~sw ~env ~config));
        let data =
          `Assoc
            [
              ("status", `String "stopped");
              ("host", `String host);
              ("port", `Int port);
            ]
        in
        let envelope = Cli_json.ok_envelope ~command:name ~data in
        (Exit_code.Ok, envelope, [])
  in
  let info = Cmd.info name ~doc:synopsis in
  let cmd =
    Cmd.v info
      Term.(
        const action $ json_flag $ host_arg $ port_arg $ mode_arg
        $ worker_target_arg $ socket_dir_arg $ drain_timeout_arg
        $ ready_timeout_arg $ park_timeout_arg $ no_vite_arg $ vite_port_arg
        $ json_events_arg $ root_arg)
  in
  { Subcommand_registry.name; synopsis; implemented = true; cmd }
