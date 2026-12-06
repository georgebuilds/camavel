let shutdown_drain_seconds () =
  match Sys.getenv_opt "SHUTDOWN_DRAIN_SECONDS" with
  | Some raw -> (
      match float_of_string_opt (String.trim raw) with
      | Some s when s > 0.0 -> s
      | _ -> 5.0)
  | None -> 5.0

let run_smoke () =
  match Shared.Ids.Post_id.of_string "pst_canary_01" with
  | Error msg ->
      prerr_endline msg;
      exit 1
  | Ok post_id ->
      let summary = App.Http.Controllers.Posts.show_summary post_id in
      let html = App.Views.Posts_jsx.render_canary ~post_id ~title:"Hello OCaml" in
      print_endline summary;
      print_endline html

let run_server () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let config = App.Config.from_env () in
  let inherited_fd =
    match App.Framework.Fd_import.listening_socket_from_env "LARAVEL_ML_LISTEN_FD" with
    | Ok opt -> opt
    | Error err ->
        Format.eprintf "fatal: %a@." App.Framework.Fd_import.pp_error err;
        exit 2
  in
  let ready_fd =
    match App.Framework.Fd_import.ready_pipe_from_env "LARAVEL_ML_READY_FD" with
    | Ok opt -> opt
    | Error err ->
        Format.eprintf "warning: ignoring LARAVEL_ML_READY_FD (%a)@."
          App.Framework.Fd_import.pp_error err;
        None
  in
  let bind : App.Framework.Http.bind =
    match inherited_fd with
    | Some fd -> `Inherited_fd fd
    | None ->
        App.Framework.Http.bind_from_env ~default_host:config.host
          ~default_port:config.port ()
  in
  Fun.protect
    ~finally:(fun () ->
      Option.iter (fun fd -> try Unix.close fd with Unix.Unix_error _ -> ()) inherited_fd)
    (fun () ->
      Eio_main.run @@ fun stdenv ->
      Eio.Switch.run @@ fun sw ->
      let clock = stdenv#clock in
      let stop_p, stop_u = Eio.Promise.create () in
      let sigterm_flag = Atomic.make false in
      let pipe_r, pipe_w = Unix.pipe ~cloexec:true () in
      Unix.set_nonblock pipe_w;
      let on_signal _ =
        Atomic.set sigterm_flag true;
        try ignore (Unix.single_write_substring pipe_w "x" 0 1) with _ -> ()
      in
      Sys.set_signal Sys.sigterm (Sys.Signal_handle on_signal);
      Sys.set_signal Sys.sigint (Sys.Signal_handle on_signal);
      Eio.Fiber.fork_daemon ~sw (fun () ->
        let rec wait_term () =
          if Atomic.get sigterm_flag then
            ()
          else
            match
              Eio.Time.with_timeout clock 0.05 (fun () ->
                Eio_unix.await_readable pipe_r;
                Ok ())
            with
            | Ok () -> ()
            | Error `Timeout -> wait_term ()
        in
        wait_term ();
        (try
           let b = Bytes.create 1 in
           ignore (Unix.read pipe_r b 0 1)
         with _ -> ());
        if not (Eio.Promise.is_resolved stop_p) then
          Eio.Promise.resolve stop_u ();
        `Stop_daemon);
      let server_config =
        {
          App.Framework.Http.Server_config.default with
          shutdown_drain_s = shutdown_drain_seconds ();
        }
      in
      let on_ready () =
        Option.iter App.Framework.Fd_import.signal_ready_and_close ready_fd
      in
      App.Application.with_env ~sw ~stdenv ~config (fun env ->
        App.Application.serve ~server_config ~bind ~on_ready ~sw ~stdenv ~env
          ~stop:stop_p ();
        App.Framework.Db.Pool.drain env.db ~timeout_s:3.0);
      (try Unix.close pipe_r with _ -> ());
      (try Unix.close pipe_w with _ -> ()))

let () =
  if Array.mem "--smoke" Sys.argv then
    run_smoke ()
  else
    run_server ()
