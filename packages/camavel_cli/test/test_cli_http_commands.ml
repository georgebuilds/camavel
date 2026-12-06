module Route = Camavel_shared.Route

let sample_routes : Route.Meta.t list =
  [
    {
      name = "posts.index";
      group = Route.Group.Web;
      meth = Route.Method.GET;
      access = "authenticated";
      pattern = "/posts";
      params = [];
    };
    {
      name = "api.posts.show";
      group = Route.Group.Api;
      meth = Route.Method.GET;
      access = "authenticated";
      pattern = "/api/posts/:post_id";
      params = [ { name = "post_id"; ts_type = "PostId" } ];
    };
  ]

let test_route_list_cli () =
  let reg = Camavel_cli.Cli_runner.default_registry () in
  (match Camavel_cli.Subcommand_registry.find reg "route:list" with
  | Some e -> Alcotest.(check bool) "route:list implemented" true e.implemented
  | None -> Alcotest.fail "route:list missing");
  (match Camavel_cli.Subcommand_registry.find reg "contract:generate" with
  | Some e ->
      Alcotest.(check bool) "contract:generate implemented" true e.implemented
  | None -> Alcotest.fail "contract:generate missing");
  let code, env, lines =
    Camavel_cli.Cmd_route_list.run_with_routes sample_routes
  in
  Alcotest.(check int) "exit 0" 0 (Camavel_cli.Exit_code.to_int code);
  Alcotest.(check bool) "ok" true env.ok;
  Alcotest.(check int) "table header + 2 rows" 3 (List.length lines);
  let code_api, env_api, _ =
    Camavel_cli.Cmd_route_list.run_with_routes ~group:Route.Group.Api
      sample_routes
  in
  Alcotest.(check int) "api exit 0" 0 (Camavel_cli.Exit_code.to_int code_api);
  Alcotest.(check int)
    "api count = 1" 1
    Yojson.Safe.Util.(member "count" env_api.data |> to_int);
  let code_dup, env_dup, _ =
    Camavel_cli.Cmd_route_list.run_with_routes
      (sample_routes @ [ List.hd sample_routes ])
  in
  Alcotest.(check int) "dup exit 1" 1 (Camavel_cli.Exit_code.to_int code_dup);
  Alcotest.(check bool) "dup not ok" false env_dup.ok

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then (
      Array.iter (fun f -> rm_rf (Filename.concat path f)) (Sys.readdir path);
      Unix.rmdir path)
    else Sys.remove path

let test_contract_generate_cli_drift () =
  let tmp =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "camavel_cli_cg_%d_%d" (Unix.getpid ())
         (int_of_float (Unix.gettimeofday () *. 1_000_000.0)))
  in
  Unix.mkdir tmp 0o755;
  let out_dir = Filename.concat tmp "gen" in
  let fixtures_dir = Filename.concat tmp "fixtures" in
  Unix.mkdir fixtures_dir 0o755;
  Fun.protect
    ~finally:(fun () -> rm_rf tmp)
    (fun () ->
      let code_gen, env_gen, _ =
        Camavel_cli.Cmd_contract_generate.run_in_process ~output_dir:out_dir
          ~fixtures_dir ~check:false ~contracts:[] ~routes:sample_routes
      in
      Alcotest.(check int)
        "gen exit 0" 0
        (Camavel_cli.Exit_code.to_int code_gen);
      Alcotest.(check string)
        "status generated" "generated"
        Yojson.Safe.Util.(member "status" env_gen.data |> to_string);
      let code_chk, env_chk, _ =
        Camavel_cli.Cmd_contract_generate.run_in_process ~output_dir:out_dir
          ~fixtures_dir ~check:true ~contracts:[] ~routes:sample_routes
      in
      Alcotest.(check int)
        "check exit 0" 0
        (Camavel_cli.Exit_code.to_int code_chk);
      Alcotest.(check string)
        "status up_to_date" "up_to_date"
        Yojson.Safe.Util.(member "status" env_chk.data |> to_string);
      let routes_ts = Filename.concat out_dir "routes.ts" in
      let oc = open_out_gen [ Open_append; Open_binary ] 0o644 routes_ts in
      output_string oc " ";
      close_out oc;
      let code_drift, env_drift, _ =
        Camavel_cli.Cmd_contract_generate.run_in_process ~output_dir:out_dir
          ~fixtures_dir ~check:true ~contracts:[] ~routes:sample_routes
      in
      Alcotest.(check int)
        "drift exit 1" 1
        (Camavel_cli.Exit_code.to_int code_drift);
      Alcotest.(check string)
        "status drift" "drift"
        Yojson.Safe.Util.(member "status" env_drift.data |> to_string);
      Alcotest.(check (list string))
        "driftedFiles" [ "routes.ts" ]
        Yojson.Safe.Util.(
          member "driftedFiles" env_drift.data |> to_list |> List.map to_string))

let () =
  Alcotest.run "cli_http_commands"
    [
      ( "cli",
        [
          Alcotest.test_case "route:list filtering and duplicate check" `Quick
            test_route_list_cli;
          Alcotest.test_case "contract:generate and --check drift detection"
            `Quick test_contract_generate_cli_drift;
        ] );
    ]
