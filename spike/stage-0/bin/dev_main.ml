open Cmdliner
module Dev_supervisor = App.Framework.Dev_supervisor

let host_arg =
  let doc = "TCP listen address for the development server." in
  Arg.(value & opt string "127.0.0.1" & info [ "host" ] ~docv:"HOST" ~doc)

let port_arg =
  let doc = "TCP listen port for the development server." in
  Arg.(value & opt int 8000 & info [ "port"; "p" ] ~docv:"PORT" ~doc)

let mode_arg =
  let doc =
    "Supervisor socket handoff mode: proxy-unix-fd (default) or direct-fd."
  in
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
    & info [ "mode" ] ~docv:"MODE" ~doc)

let worker_target_arg =
  let doc = "Dune build target for the supervised HTTP worker." in
  Arg.(
    value
    & opt string "bin/main.bc"
    & info [ "worker-target" ] ~docv:"TARGET" ~doc)

let socket_dir_arg =
  let doc = "Directory for per-generation Unix domain sockets." in
  Arg.(
    value
    & opt string "storage/dev"
    & info [ "socket-dir" ] ~docv:"DIR" ~doc)

let drain_timeout_arg =
  let doc = "Graceful SIGTERM drain timeout in seconds before SIGKILL." in
  Arg.(value & opt float 5.0 & info [ "drain-timeout" ] ~docv:"SECONDS" ~doc)

let ready_timeout_arg =
  let doc = "Worker readiness handshake timeout in seconds." in
  Arg.(value & opt float 10.0 & info [ "ready-timeout" ] ~docv:"SECONDS" ~doc)

let park_timeout_arg =
  let doc = "Maximum request park duration during cold or recovery swaps." in
  Arg.(
    value
    & opt float 10.0
    & info [ "swap-park-timeout" ] ~docv:"SECONDS" ~doc)

let no_vite_arg =
  let doc = "Disable automatic companion Vite dev server process." in
  Arg.(value & flag & info [ "no-vite" ] ~doc)

let vite_port_arg =
  let doc = "Port for the companion Vite dev server." in
  Arg.(value & opt int 5173 & info [ "vite-port" ] ~docv:"PORT" ~doc)

let json_events_arg =
  let doc = "Emit newline-delimited JSON lifecycle events on stderr." in
  Arg.(value & flag & info [ "json-events" ] ~doc)

let run_supervisor host port mode worker_target socket_dir drain_timeout_s
    ready_timeout_s swap_park_timeout_s no_vite vite_port json_events =
  let config : Dev_supervisor.config =
    {
      host;
      port;
      mode;
      worker_target;
      socket_dir;
      drain_timeout_s;
      ready_timeout_s;
      swap_park_timeout_s;
      vite_enabled = not no_vite;
      vite_port;
      json_events;
    }
  in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  Dev_supervisor.run ~sw ~env ~config;
  0

let cmd =
  let info =
    Cmd.info "spike-dev"
      ~doc:"Port-holding hot-reload supervisor over Dune watch RPC and inherited sockets."
  in
  Cmd.v info
    Term.(
      const run_supervisor $ host_arg $ port_arg $ mode_arg $ worker_target_arg
      $ socket_dir_arg $ drain_timeout_arg $ ready_timeout_arg
      $ park_timeout_arg $ no_vite_arg $ vite_port_arg $ json_events_arg)

let () = exit (Cmd.eval' cmd)
