let all_routes = Helpdesk_app.Application.route_meta

let all_contracts =
  Helpdesk_shared.Tickets_contract.all @ Helpdesk_shared.Posts_contract.all
  @ Helpdesk_shared.Auth_contract.all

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
  let out = ref "resources/js/generated" in
  let fixtures = ref "test/fixtures/contracts" in
  let check = ref false in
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
    | "--check" ->
        check := true;
        incr i
    | _ -> incr i
  done;
  (!out, !fixtures, !check)

let handle_contract_generate argv =
  let output_dir, fixtures_dir, check = parse_contract_gen_args argv in
  match
    Camavel_http.Contract_ts.generate ~output_dir ~fixtures_dir ~check
      ~contracts:all_contracts ~routes:all_routes
  with
  | Ok manifest ->
      let status = if check then "up_to_date" else "generated" in
      let doc =
        `Assoc
          [
            ("schemaVersion", `Int manifest.schema_version);
            ("status", `String status);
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
  Helpdesk_app.Kernel.register_queries ();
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
  | _ -> if Sys.file_exists ".env" then Some ".env" else None

let handle_pilot_seed () =
  let dotenv_path = default_dotenv_path () in
  let cfg =
    match Helpdesk_app.Config.load ?dotenv_path () with
    | Ok c -> c.framework
    | Error issues ->
        prerr_endline (Camavel.Config.Boot_error.to_human_string issues);
        exit 3
  in
  Eio_main.run @@ fun stdenv ->
  Eio.Switch.run @@ fun sw ->
  Camavel.Env.with_live ~sw ~stdenv ~config:cfg (fun env ->
      let hash =
        let fast_cost =
          {
            Camavel.Auth.Password.owasp_production with
            m_cost_kib = 1024;
            t_cost = 1;
          }
        in
        Camavel.Auth.Password.hash ~pool:env.executor_pool ~cost:fast_cost
          "PilotPass123!"
        |> Result.get_ok |> Camavel.Auth.Password.to_phc_string
      in
      let lead_id =
        Result.get_ok
          (Camavel_shared.Ids.User_id.of_string
             "01939b54-7c20-7000-8000-000000000010")
      in
      let agent_id =
        Result.get_ok
          (Camavel_shared.Ids.User_id.of_string
             "01939b54-7c20-7000-8000-000000000011")
      in
      let team_id =
        Result.get_ok
          (Helpdesk_shared.Tickets_contract.Support_team_id.of_string
             "01939b54-7c20-7000-8000-000000000020")
      in
      let ticket_id =
        Result.get_ok
          (Helpdesk_shared.Tickets_contract.Ticket_id.of_string
             "01939b54-7c20-7000-8000-000000000101")
      in
      let existing_lead =
        Helpdesk_app.Models.Accounts.find_by_email env.db "lead@alpha.test"
      in
      let existing_agent =
        Helpdesk_app.Models.Accounts.find_by_email env.db "agent@alpha.test"
      in
      let seeded =
        Camavel_db.Tx.transaction env.db (fun tx ->
            let ensure_user existing id email =
              match existing with
              | Some (u : Helpdesk_app.Models.Accounts.user) -> u.id
              | None -> (
                  match
                    Helpdesk_app.Models.Accounts.create_user tx ~id ~email
                      ~password_hash:hash
                      ~email_verified_at:(Some "2026-01-01T00:00:00Z")
                  with
                  | Ok u -> u.id
                  | Error `Email_taken -> id)
            in
            let actual_lead_id =
              ensure_user existing_lead lead_id "lead@alpha.test"
            in
            let actual_agent_id =
              ensure_user existing_agent agent_id "agent@alpha.test"
            in
            let team =
              Helpdesk_app.Models.Helpdesk.create_team_tx tx ~id:team_id
                ~slug:"alpha" ~name:"Team Alpha"
            in
            Helpdesk_app.Models.Helpdesk.add_membership_tx tx ~team_id:team.id
              ~user_id:actual_lead_id
              ~role:Helpdesk_shared.Tickets_contract.Lead;
            Helpdesk_app.Models.Helpdesk.add_membership_tx tx ~team_id:team.id
              ~user_id:actual_agent_id
              ~role:Helpdesk_shared.Tickets_contract.Agent;
            let ticket =
              match
                Helpdesk_app.Models.Helpdesk.find_ticket_tx tx ticket_id
              with
              | Some existing -> existing
              | None ->
                  Helpdesk_app.Models.Helpdesk.create_ticket_tx tx ~id:ticket_id
                    ~team_id:team.id ~reporter_id:actual_lead_id
                    ~assignee_id:actual_agent_id
                    ~escalation_seq:9007199254740993L
                    {
                      subject = "TLS handshake timeout on EU edge";
                      description =
                        "Customer reports intermittent 502 responses during \
                         TLS resumption.";
                      priority = Helpdesk_shared.Tickets_contract.High;
                      sla_due_at = "2026-12-31T23:59:59Z";
                    }
            in
            Ok ticket)
      in
      match seeded with
      | Ok t ->
          let doc =
            `Assoc
              [
                ("ok", `Bool true);
                ("leadEmail", `String "lead@alpha.test");
                ("leadPassword", `String "PilotPass123!");
                ("agentEmail", `String "agent@alpha.test");
                ( "agentId",
                  `String (Camavel_shared.Ids.User_id.to_string agent_id) );
                ( "ticketId",
                  `String
                    (Helpdesk_shared.Tickets_contract.Ticket_id.to_string t.id)
                );
              ]
          in
          print_endline (Yojson.Safe.to_string doc);
          exit 0
      | Error () -> exit 1)

let run_smoke () =
  Eio_main.run @@ fun _env ->
  Eio.Switch.run @@ fun sw ->
  Camavel.Application.with_managed_resources ~sw Helpdesk_app.Kernel.app
    (fun () ->
      Printf.printf "%s ready (%s)\n%!"
        (Camavel.Application.app_name Helpdesk_app.Kernel.app)
        Helpdesk_app.Kernel.canary_summary)

let run_server () =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let dotenv_path = default_dotenv_path () in
  let app_cfg =
    match Helpdesk_app.Config.load ?dotenv_path () with
    | Ok cfg -> cfg
    | Error issues ->
        prerr_endline (Camavel.Config.Boot_error.to_human_string issues);
        exit 3
  in
  let cfg = app_cfg.framework in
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
                  let inertia_assets =
                    match
                      Camavel_inertia.Vite.resolve ~public_dir:cfg.public_dir
                        ~dev_vite_origin:cfg.dev_vite_origin ()
                    with
                    | Ok assets ->
                        Camavel.Env.set_asset_version env assets.asset_version;
                        assets
                    | Error _
                      when cfg.app_env <> Camavel.Config.App_env.Production ->
                        Camavel_inertia.Vite.test_stub
                          ~asset_version:(Camavel.Env.current_asset_version env)
                          ()
                    | Error err ->
                        failwith (Camavel_inertia.Vite.error_to_string err)
                  in
                  let handler =
                    Helpdesk_app.Application.make_handler ~inertia_assets
                      ~default_team_slug:app_cfg.default_team_slug
                      ~posts_per_page:app_cfg.posts_per_page env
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
  else if Array.length Sys.argv >= 2 && String.equal Sys.argv.(1) "--pilot-seed"
  then handle_pilot_seed ()
  else if
    Array.length Sys.argv >= 2
    && String.equal Sys.argv.(1) "--camavel-queue-work"
  then
    exit
      (Camavel.Worker_cli.run_from_argv ~argv:Sys.argv
         ~build_registry:Helpdesk_app.Jobs.Job_registry.build ())
  else if
    Array.length Sys.argv >= 2
    && String.equal Sys.argv.(1) "--camavel-schedule-list"
  then
    exit
      (Camavel.Schedule_cli.run_list_from_argv ~argv:Sys.argv
         ~build_registry:Helpdesk_app.Console.Schedule_kernel.build ())
  else if
    Array.length Sys.argv >= 2
    && String.equal Sys.argv.(1) "--camavel-schedule-run"
  then
    exit
      (Camavel.Schedule_cli.run_tick_from_argv ~argv:Sys.argv
         ~build_registry:Helpdesk_app.Console.Schedule_kernel.build ())
  else if
    Array.length Sys.argv >= 2
    && String.equal Sys.argv.(1) "--camavel-schedule-work"
  then
    exit
      (Camavel.Schedule_cli.run_work_from_argv ~argv:Sys.argv
         ~build_registry:Helpdesk_app.Console.Schedule_kernel.build ())
  else if Array.mem "--smoke" Sys.argv then run_smoke ()
  else run_server ()
