(* MIT License. TypeScript React starter executable sharing Starter_app and Starter_shared. *)

let all_routes = Starter_app.Application.route_meta

let all_contracts =
  Starter_shared.Posts_contract.all @ Starter_shared.Auth_contract.all
  @ Starter_shared.Billing_contract.all

let route_meta_to_yojson (r : Camavel_shared.Route.Meta.t) : Yojson.Safe.t =
  `Assoc
    [
      ("name", `String r.name);
      ("group", `String (Camavel_shared.Route.Group.to_string r.group));
      ("method", `String (Camavel_shared.Route.Method.to_string r.meth));
      ("access", `String r.access);
      ("pattern", `String r.pattern);
      ( "params",
        `List
          (List.map
             (fun (p : Camavel_shared.Route.Meta.param_meta) ->
               `Assoc
                 [ ("name", `String p.name); ("tsType", `String p.ts_type) ])
             r.params) );
    ]

let handle_route_list_json () =
  let doc =
    `Assoc
      [
        ("schemaVersion", `Int 1);
        ("routes", `List (List.map route_meta_to_yojson all_routes));
      ]
  in
  print_endline (Yojson.Safe.to_string doc);
  exit 0

let parse_contract_gen_args argv =
  let out = ref "starter-react/resources/js/generated" in
  let fixtures = ref "starter/test/fixtures/contracts" in
  let check = ref false in
  let target = ref "react" in
  let len = Array.length argv in
  let i = ref 2 in
  while !i < len do
    match argv.(!i) with
    | ("--out" | "-o") when !i + 1 < len ->
        out := argv.(!i + 1);
        i := !i + 2
    | "--fixtures-dir" when !i + 1 < len ->
        fixtures := argv.(!i + 1);
        i := !i + 2
    | "--target" when !i + 1 < len ->
        target := argv.(!i + 1);
        i := !i + 2
    | "--check" ->
        check := true;
        incr i
    | _ -> incr i
  done;
  (!out, !fixtures, !check, !target)

let handle_contract_generate argv =
  let output_dir, fixtures_dir, check, target_raw =
    parse_contract_gen_args argv
  in
  let target =
    match Camavel_http.Contract_ts.target_of_string target_raw with
    | Ok t -> t
    | Error msg ->
        let doc =
          `Assoc
            [
              ("schemaVersion", `Int 1);
              ("status", `String "invalid_target");
              ("target", `String target_raw);
              ("outputDir", `String output_dir);
              ("customFixturesVerified", `Int 0);
              ("driftedFiles", `List []);
              ("files", `Assoc []);
              ("messages", `List [ `String msg ]);
            ]
        in
        print_endline (Yojson.Safe.to_string doc);
        exit 2
  in
  let target_str = Camavel_http.Contract_ts.target_to_string target in
  match
    Camavel_http.Contract_ts.generate ~target ~output_dir ~fixtures_dir ~check
      ~contracts:all_contracts ~routes:all_routes ()
  with
  | Ok manifest ->
      let status = if check then "up_to_date" else "generated" in
      let doc =
        `Assoc
          [
            ("schemaVersion", `Int manifest.schema_version);
            ("status", `String status);
            ("target", `String target_str);
            ("outputDir", `String output_dir);
            ("customFixturesVerified", `Int manifest.custom_fixtures_verified);
            ("driftedFiles", `List []);
            ( "files",
              `Assoc
                (List.map
                   (fun (k, v) -> (k, `String ("sha256:" ^ v)))
                   manifest.files) );
          ]
      in
      print_endline (Yojson.Safe.to_string doc);
      exit 0
  | Error (Camavel_http.Contract_ts.Drift drifted) ->
      let msg =
        "Generated TypeScript artifacts are out of date: "
        ^ String.concat ", " drifted
      in
      let doc =
        `Assoc
          [
            ("schemaVersion", `Int 1);
            ("status", `String "drift");
            ("target", `String target_str);
            ("outputDir", `String output_dir);
            ("customFixturesVerified", `Int 0);
            ("driftedFiles", `List (List.map (fun f -> `String f) drifted));
            ("files", `Assoc []);
            ("messages", `List [ `String msg ]);
          ]
      in
      print_endline (Yojson.Safe.to_string doc);
      exit 1
  | Error (Camavel_http.Contract_ts.Fixture_errors errs) ->
      let messages =
        List.map
          (fun (e : Camavel_http.Contract_yojson.fixture_error) ->
            Printf.sprintf "%s (%s): %s" e.contract_name e.fixture e.reason)
          errs
      in
      let doc =
        `Assoc
          [
            ("schemaVersion", `Int 1);
            ("status", `String "fixture_error");
            ("target", `String target_str);
            ("outputDir", `String output_dir);
            ("customFixturesVerified", `Int 0);
            ("driftedFiles", `List []);
            ("files", `Assoc []);
            ("messages", `List (List.map (fun m -> `String m) messages));
          ]
      in
      print_endline (Yojson.Safe.to_string doc);
      exit 1
  | Error (Camavel_http.Contract_ts.Route_errors errs) ->
      let doc =
        `Assoc
          [
            ("schemaVersion", `Int 1);
            ("status", `String "route_error");
            ("target", `String target_str);
            ("outputDir", `String output_dir);
            ("customFixturesVerified", `Int 0);
            ("driftedFiles", `List []);
            ("files", `Assoc []);
            ("messages", `List (List.map (fun m -> `String m) errs));
          ]
      in
      print_endline (Yojson.Safe.to_string doc);
      exit 1
  | Error (Camavel_http.Contract_ts.Io_error msg) ->
      let doc =
        `Assoc
          [
            ("schemaVersion", `Int 1);
            ("status", `String "io_error");
            ("target", `String target_str);
            ("outputDir", `String output_dir);
            ("customFixturesVerified", `Int 0);
            ("driftedFiles", `List []);
            ("files", `Assoc []);
            ("messages", `List [ `String msg ]);
          ]
      in
      print_endline (Yojson.Safe.to_string doc);
      exit 2

let parse_db_check_args argv =
  let db_url = ref None in
  let sqlite_url = ref None in
  let len = Array.length argv in
  let i = ref 2 in
  while !i < len do
    match argv.(!i) with
    | "--database-url" when !i + 1 < len ->
        db_url := Some argv.(!i + 1);
        i := !i + 2
    | "--sqlite-url" when !i + 1 < len ->
        sqlite_url := Some argv.(!i + 1);
        i := !i + 2
    | _ -> incr i
  done;
  (!db_url, !sqlite_url)

let handle_db_check argv =
  Starter_app.Kernel.register_queries ();
  let db_url_opt, sqlite_url_opt = parse_db_check_args argv in
  match db_url_opt with
  | None ->
      print_endline
        (Yojson.Safe.to_string
           (`Assoc [ ("error", `String "Missing --database-url") ]));
      exit 2
  | Some raw_pg -> (
      match Camavel_db.Database_url.parse raw_pg with
      | Error err ->
          print_endline
            (Yojson.Safe.to_string
               (`Assoc
                  [
                    ( "error",
                      `String (Camavel_db.Database_url.error_to_string err) );
                  ]));
          exit 2
      | Ok parsed_pg -> (
          let pg_uri =
            Camavel_db.Database_url.expose_uri_for_driver parsed_pg
          in
          let sqlite_uri_res =
            match sqlite_url_opt with
            | None -> Ok None
            | Some raw_sq -> (
                match Camavel_db.Database_url.parse raw_sq with
                | Ok parsed_sq ->
                    Ok
                      (Some
                         (Camavel_db.Database_url.expose_uri_for_driver
                            parsed_sq))
                | Error err ->
                    Error (Camavel_db.Database_url.error_to_string err))
          in
          match sqlite_uri_res with
          | Error msg ->
              print_endline
                (Yojson.Safe.to_string (`Assoc [ ("error", `String msg) ]));
              exit 2
          | Ok sqlite_url -> (
              let entries = Camavel_db.Query_registry.all () in
              match
                Camavel_db.Db_check.run ~database_url:pg_uri ?sqlite_url
                  ~entries ()
              with
              | Error msg ->
                  print_endline
                    (Yojson.Safe.to_string (`Assoc [ ("error", `String msg) ]));
                  exit 4
              | Ok report ->
                  print_endline
                    (Yojson.Safe.to_string
                       (Camavel_db.Db_check.report_to_yojson report));
                  exit (if report.passed then 0 else 5))))

let default_dotenv_path () =
  match Sys.getenv_opt "CAMAVEL_DOTENV_PATH" with
  | Some p when String.length (String.trim p) > 0 -> Some (String.trim p)
  | _ ->
      if Sys.file_exists ".env" then Some ".env"
      else if Sys.file_exists "starter-react/.env" then
        Some "starter-react/.env"
      else if Sys.file_exists "starter/.env" then Some "starter/.env"
      else None

let run_smoke () =
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  Camavel.Application.with_managed_resources ~sw Starter_app.Kernel.app
    (fun () ->
      Printf.printf "%s ready (react-ts, %s)\n%!"
        (Camavel.Application.app_name Starter_app.Kernel.app)
        Starter_app.Kernel.canary_summary)

let run_server () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let dotenv_path = default_dotenv_path () in
  let starter_cfg =
    match Starter_app.Config.load ?dotenv_path () with
    | Ok cfg -> cfg
    | Error issues ->
        prerr_endline (Camavel.Config.Boot_error.to_human_string issues);
        exit 3
  in
  let public_dir =
    let configured = starter_cfg.framework.public_dir in
    if
      String.equal configured "public"
      && (not (Sys.file_exists configured))
      && Sys.file_exists "starter-react/public"
    then "starter-react/public"
    else configured
  in
  let cfg = { starter_cfg.framework with public_dir } in
  let inherited_fd =
    match Camavel_http.Fd_import.listening_socket_from_env () with
    | Ok opt -> opt
    | Error err ->
        Format.eprintf "fatal: %a@." Camavel_http.Fd_import.pp_error err;
        exit 2
  in
  let ready_fd =
    match Camavel_http.Fd_import.ready_pipe_from_env () with
    | Ok opt -> opt
    | Error err ->
        Format.eprintf "warning: ignoring CAMAVEL_READY_FD (%a)@."
          Camavel_http.Fd_import.pp_error err;
        None
  in
  let bind =
    match inherited_fd with
    | Some fd -> `Inherited_fd fd
    | None -> (
        match
          Camavel_http.Server.bind_from_env ~default_host:cfg.host
            ~default_port:cfg.port ()
        with
        | Ok b -> b
        | Error err ->
            Format.eprintf "fatal: %a@." Camavel_http.Fd_import.pp_error err;
            exit 2)
  in
  Fun.protect
    ~finally:(fun () ->
      Option.iter
        (fun fd -> try Unix.close fd with Unix.Unix_error _ -> ())
        inherited_fd)
    (fun () ->
      Eio_main.run @@ fun stdenv ->
      Eio.Switch.run @@ fun sw ->
      let clock = (stdenv#clock :> float Eio.Time.clock_ty Eio.Resource.t) in
      Camavel.Shutdown.with_graceful_shutdown ~sw ~clock ~handle_signals:true
        ~drain_timeout_s:cfg.shutdown_drain_s (fun shutdown ->
          let stop_p = Camavel.Shutdown.stop_promise shutdown in
          Camavel.Env.with_live ~sw ~stdenv ~config:cfg ~shutdown (fun env ->
              Fun.protect
                ~finally:(fun () ->
                  Eio.Cancel.protect (fun () ->
                      Camavel_db.Pool.drain env.db
                        ~timeout_s:(Float.min 3.0 cfg.shutdown_drain_s)))
                (fun () ->
                  (match
                     Camavel.Storage.Local.sweep_stale_tmp ~fs:env.fs
                       ~clock:env.clock ~root:cfg.storage_local_root ()
                   with
                  | Ok _ -> ()
                  | Error err ->
                      Camavel.Telemetry.Log.warn ~component:"storage.local"
                        ~event:"storage.tmp_sweep_failed"
                        ~fields:
                          [
                            ( "error",
                              `String
                                (Format.asprintf "%a" Camavel.Storage.pp_error
                                   err) );
                          ]
                        "Failed to sweep stale upload temp files");
                  let job_registry = Starter_app.Jobs.Job_registry.build env in
                  if
                    Camavel.Config.App_env.equal cfg.app_env
                      Camavel.Config.App_env.Development
                  then
                    Eio.Fiber.fork ~sw (fun () ->
                        let worker_id =
                          Printf.sprintf "dev-%d" (Unix.getpid ())
                        in
                        let rec loop () =
                          if Eio.Promise.is_resolved stop_p then ()
                          else
                            let had_work =
                              try
                                match
                                  Camavel_db.Jobs.claim_next env.db ~worker_id
                                    ~queues:[ "default"; "mail" ] ~lease_s:30.0
                                with
                                | None -> false
                                | Some rec_ ->
                                    (match
                                       Camavel.Telemetry.worker_around_handler
                                         env.telemetry rec_ (fun () ->
                                           Camavel_db.Jobs.run_record env.db
                                             job_registry rec_)
                                     with
                                    | Ok () -> ()
                                    | Error err_msg ->
                                        Camavel.Telemetry.Log.warn
                                          ~component:"jobs.dev_worker"
                                          ~event:"job.failed"
                                          ~fields:
                                            [
                                              ( "jobId",
                                                `Intlit
                                                  (Int64.to_string rec_.id) );
                                              ("jobName", `String rec_.job_name);
                                              ("error", `String err_msg);
                                            ]
                                          "Dev queue worker job failed");
                                    true
                              with
                              | Eio.Cancel.Cancelled _ as exn -> raise exn
                              | exn ->
                                  Camavel.Telemetry.Log.warn
                                    ~component:"jobs.dev_worker"
                                    ~event:"worker.error"
                                    ~fields:
                                      [
                                        ( "error",
                                          `String (Printexc.to_string exn) );
                                      ]
                                    "Dev queue worker error";
                                  false
                            in
                            if not had_work then
                              Eio.Fiber.first
                                (fun () -> Eio.Promise.await stop_p)
                                (fun () -> Eio.Time.sleep env.clock 0.5);
                            loop ()
                        in
                        loop ());
                  let inertia_assets =
                    match
                      Camavel_inertia.Vite.resolve
                        ~entry_key:"resources/js/app.tsx"
                        ~public_dir:cfg.public_dir
                        ~dev_vite_origin:cfg.dev_vite_origin ()
                    with
                    | Ok assets ->
                        Camavel.Env.set_asset_version env assets.asset_version;
                        assets
                    | Error _
                      when cfg.app_env <> Camavel.Config.App_env.Production ->
                        Camavel_inertia.Vite.test_stub
                          ~entry_js:"resources/js/app.tsx"
                          ~asset_version:(Camavel.Env.current_asset_version env)
                          ()
                    | Error err ->
                        failwith (Camavel_inertia.Vite.error_to_string err)
                  in
                  let handler =
                    Starter_app.Application.make_handler ~inertia_assets
                      ~entry_key:"resources/js/app.tsx" ~react_refresh:true
                      ~default_team_slug:starter_cfg.default_team_slug
                      ~posts_per_page:starter_cfg.posts_per_page env
                  in
                  let server_config : Camavel_http.Server.Config.t =
                    {
                      Camavel_http.Server.Config.default with
                      header_read_timeout_s = cfg.header_read_timeout_s;
                      idle_keepalive_timeout_s = cfg.idle_keepalive_timeout_s;
                      request_deadline_s = cfg.request_deadline_s;
                      default_max_body_bytes = cfg.max_body_bytes;
                      readiness_grace_s = cfg.shutdown_readiness_grace_s;
                      shutdown_drain_s = cfg.shutdown_drain_s;
                    }
                  in
                  let on_ready () =
                    Option.iter Camavel_http.Fd_import.signal_ready_and_close
                      ready_fd
                  in
                  let eio_env =
                    object
                      method net =
                        (stdenv#net
                          :> [ `Generic | `Unix ] Eio.Net.ty Eio.Resource.t)

                      method clock = clock
                    end
                  in
                  Camavel_http.Server.serve ~sw ~env:eio_env
                    ~config:server_config ~bind ~stop:stop_p
                    ~is_draining:(fun () ->
                      Camavel.Shutdown.is_draining shutdown)
                    ~readiness_grace_s:cfg.shutdown_readiness_grace_s ~on_ready
                    handler))))

let () =
  if
    Array.length Sys.argv >= 2
    && String.equal Sys.argv.(1) "--camavel-route-list-json"
  then handle_route_list_json ()
  else if
    Array.length Sys.argv >= 2
    && String.equal Sys.argv.(1) "--camavel-contract-generate"
  then handle_contract_generate Sys.argv
  else if
    Array.length Sys.argv >= 2 && String.equal Sys.argv.(1) "--camavel-db-check"
  then handle_db_check Sys.argv
  else if
    Array.length Sys.argv >= 2
    && String.equal Sys.argv.(1) "--camavel-queue-work"
  then
    exit
      (Camavel.Worker_cli.run_from_argv ~argv:Sys.argv
         ~build_registry:Starter_app.Jobs.Job_registry.build ())
  else if
    Array.length Sys.argv >= 2
    && String.equal Sys.argv.(1) "--camavel-schedule-list"
  then
    exit
      (Camavel.Schedule_cli.run_list_from_argv ~argv:Sys.argv
         ~build_registry:Starter_app.Console.Schedule_kernel.build ())
  else if
    Array.length Sys.argv >= 2
    && String.equal Sys.argv.(1) "--camavel-schedule-run"
  then
    exit
      (Camavel.Schedule_cli.run_tick_from_argv ~argv:Sys.argv
         ~build_registry:Starter_app.Console.Schedule_kernel.build ())
  else if
    Array.length Sys.argv >= 2
    && String.equal Sys.argv.(1) "--camavel-schedule-work"
  then
    exit
      (Camavel.Schedule_cli.run_work_from_argv ~argv:Sys.argv
         ~build_registry:Starter_app.Console.Schedule_kernel.build ())
  else if Array.mem "--smoke" Sys.argv then run_smoke ()
  else run_server ()
